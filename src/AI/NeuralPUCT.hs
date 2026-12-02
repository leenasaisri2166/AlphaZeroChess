{-# LANGUAGE BangPatterns #-}

module AI.NeuralPUCT
    ( NeuralNode(..)
    , NeuralSearchConfig(..)
    , NeuralSearchResult(..)
    , NeuralEvaluator
    , defaultSearchConfig
    , createNeuralNode
    , neuralPUCTScore
    , neuralSearchWith
    , neuralSearchWithRoot
    , neuralSearch
    , visitPolicy
    ) where

import Chess.Types
import Chess.Move
import Chess.Rules
import AI.NeuralBridge

import Control.Monad (unless)
import Data.List (maximumBy)
import Data.Ord (comparing)

type NeuralEvaluator = GameState -> IO NeuralPrediction

data NeuralSearchConfig = NeuralSearchConfig
    { simulationCount :: Int
    , explorationFactor :: Double
    } deriving (Show, Eq)

defaultSearchConfig :: NeuralSearchConfig
defaultSearchConfig =
    NeuralSearchConfig
        { simulationCount = 50
        , explorationFactor = 1.5
        }

data NeuralNode = NeuralNode
    { nnState :: GameState
    , nnMove :: Maybe Move
    , nnPrior :: Double
    , nnVisits :: !Int
    , nnValueSum :: !Double
    , nnExpanded :: Bool
    , nnChildren :: [NeuralNode]
    } deriving (Show)

data NeuralSearchResult = NeuralSearchResult
    { neuralBestMove :: Maybe Move
    , neuralRootVisits :: Int
    , neuralRootValue :: Double
    , neuralStatistics :: [(Move, Int, Double, Double)]
    , neuralVisitPolicy :: [(Move, Double)]
    } deriving (Show)

createNeuralNode :: GameState -> Maybe Move -> Double -> NeuralNode
createNeuralNode state move prior =
    NeuralNode
        { nnState = state
        , nnMove = move
        , nnPrior = prior
        , nnVisits = 0
        , nnValueSum = 0
        , nnExpanded = False
        , nnChildren = []
        }

averageValue :: NeuralNode -> Double
averageValue node
    | nnVisits node == 0 = 0
    | otherwise = nnValueSum node / fromIntegral (nnVisits node)

terminalValue :: GameState -> Maybe Double
terminalValue state =
    case gameResult state of
        Ongoing -> Nothing
        Checkmate winner ->
            Just (if winner == activeColor state then 1 else -1)
        _ -> Just 0

updateNode :: Double -> NeuralNode -> NeuralNode
updateNode value node =
    node
        { nnVisits = nnVisits node + 1
        , nnValueSum = nnValueSum node + value
        }

neuralPUCTScore
    :: Double
    -> Double
    -> Double
    -> Int
    -> Int
    -> Double
neuralPUCTScore constant q prior parentVisits childVisits =
    q + constant
        * prior
        * sqrt (fromIntegral (max 1 parentVisits))
        / fromIntegral (1 + childVisits)

selectChild :: NeuralSearchConfig -> NeuralNode -> (Int, NeuralNode)
selectChild config parent =
    maximumBy (comparing score) (zip [0..] (nnChildren parent))
  where
    score (_, child) =
        neuralPUCTScore
            (explorationFactor config)
            (negate (averageValue child))
            (nnPrior child)
            (nnVisits parent)
            (nnVisits child)

validatePrediction :: GameState -> NeuralPrediction -> IO ()
validatePrediction state prediction = do
    let legal = legalMoves state
        policy = neuralPolicy prediction
        value = neuralValue prediction
        validNumber number = not (isNaN number || isInfinite number)
        validPrior prior = validNumber prior && prior >= 0 && prior <= 1
        matchingMoves =
            length legal == length policy
            && all
                (\move -> length (filter ((== move) . fst) policy) == 1)
                legal

    unless
        (validNumber value && value >= -1 && value <= 1) $
        ioError (userError "Invalid neural value")

    unless matchingMoves $
        ioError (userError "Neural policy moves disagree")

    unless (all (validPrior . snd) policy) $
        ioError (userError "Invalid neural priors")

    unless (abs (sum (map snd policy) - 1) < 0.000001) $
        ioError (userError "Policy is not normalized")

expandNode
    :: NeuralEvaluator
    -> NeuralNode
    -> IO (NeuralNode, Double)
expandNode evaluator node = do
    prediction <- evaluator (nnState node)
    validatePrediction (nnState node) prediction
    let children =
            [ createNeuralNode (applyMove (nnState node) move) (Just move) prior
            | (move, prior) <- neuralPolicy prediction
            ]
        expandedNode =
            node
                { nnExpanded = True
                , nnChildren = children
                }
    return (expandedNode, neuralValue prediction)

replaceAt :: Int -> a -> [a] -> [a]
replaceAt index replacement items =
    take index items ++ [replacement] ++ drop (index + 1) items

simulate
    :: NeuralEvaluator
    -> NeuralSearchConfig
    -> NeuralNode
    -> IO (NeuralNode, Double)
simulate evaluator config node =
    case terminalValue (nnState node) of
        Just value ->
            return (updateNode value node, value)
        Nothing
            | not (nnExpanded node) -> do
                (expanded, value) <- expandNode evaluator node
                return (updateNode value expanded, value)
            | otherwise -> do
                let (index, child) = selectChild config node
                (updatedChild, childValue) <-
                    simulate evaluator config child
                let value = negate childValue
                    children = replaceAt index updatedChild (nnChildren node)
                    updatedNode = node { nnChildren = children }
                return (updateNode value updatedNode, value)

visitPolicy :: Double -> [NeuralNode] -> [(Move, Double)]
visitPolicy temperature children
    | null entries = []
    | temperature <= 0 =
        let (best, _) = maximumBy (comparing snd) entries
        in [(move, if move == best then 1 else 0) | (move, _) <- entries]
    | maxVisits == 0 =
        [(move, 1 / fromIntegral (length entries)) | (move, _) <- entries]
    | otherwise =
        let weights =
                [ (move, (fromIntegral visits / fromIntegral maxVisits)
                    ** (1 / temperature))
                | (move, visits) <- entries
                ]
            total = sum (map snd weights)
        in [(move, weight / total) | (move, weight) <- weights]
  where
    entries =
        [(move, nnVisits child)
        | child <- children
        , Just move <- [nnMove child]
        ]
    maxVisits = maximum (0 : map snd entries)

neuralSearchWith
    :: NeuralEvaluator
    -> NeuralSearchConfig
    -> GameState
    -> IO NeuralSearchResult
neuralSearchWith evaluator =
    neuralSearchWithRoot evaluator evaluator

neuralSearchWithRoot
    :: NeuralEvaluator
    -> NeuralEvaluator
    -> NeuralSearchConfig
    -> GameState
    -> IO NeuralSearchResult
neuralSearchWithRoot rootEvaluator evaluator config state = do
    unless
        (simulationCount config > 0
            && explorationFactor config >= 0
            && not (isNaN (explorationFactor config))
            && not (isInfinite (explorationFactor config))) $
        ioError (userError "Invalid search configuration")

    let root = createNeuralNode state Nothing 1
    case terminalValue state of
        Just value ->
            return NeuralSearchResult
                { neuralBestMove = Nothing
                , neuralRootVisits = 0
                , neuralRootValue = value
                , neuralStatistics = []
                , neuralVisitPolicy = []
                }
        Nothing -> do
            (expandedRoot, _) <- expandNode rootEvaluator root
            finalRoot <- searchLoop (simulationCount config) expandedRoot
            let children = nnChildren finalRoot
                best =
                    case children of
                        [] -> Nothing
                        _ -> nnMove (maximumBy (comparing nnVisits) children)
                statistics =
                    [ (move, nnVisits child, negate (averageValue child), nnPrior child)
                    | child <- children
                    , Just move <- [nnMove child]
                    ]
            return NeuralSearchResult
                { neuralBestMove = best
                , neuralRootVisits = nnVisits finalRoot
                , neuralRootValue = averageValue finalRoot
                , neuralStatistics = statistics
                , neuralVisitPolicy = visitPolicy 1.0 children
                }
  where
    searchLoop 0 !root = return root
    searchLoop remaining !root = do
        (updated, _) <- simulate evaluator config root
        searchLoop (remaining - 1) updated

neuralSearch
    :: NeuralEngine
    -> NeuralSearchConfig
    -> GameState
    -> IO NeuralSearchResult
neuralSearch engine =
    neuralSearchWith (predictPosition engine)
