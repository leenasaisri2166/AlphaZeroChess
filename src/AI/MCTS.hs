module AI.MCTS
    ( Node(..)
    , SearchResult(..)
    , initialNode
    , search
    , searchBestMove
    , runSimulation
    , uctScore
    ) where

import Chess.Types
import Chess.Move
import Chess.Rules

import Data.Array ((!))
import Data.Bits (xor, shiftL, shiftR)
import Data.List (maximumBy)
import Data.Ord (comparing)
import Data.Word (Word64)

data Node = Node
    { nodeState :: GameState
    , nodeMove :: Maybe Move
    , nodeVisits :: Int
    , nodeValue :: Double
    , nodeUntried :: [Move]
    , nodeChildren :: [Node]
    } deriving (Show)

data SearchResult = SearchResult
    { bestMove :: Maybe Move
    , totalSimulations :: Int
    , rootVisits :: Int
    , candidateStats :: [(Move, Int, Double)]
    } deriving (Show)

initialNode :: GameState -> Maybe Move -> Node
initialNode state move =
    Node
        { nodeState = state
        , nodeMove = move
        , nodeVisits = 0
        , nodeValue = 0.0
        , nodeUntried =
            if gameResult state == Ongoing
                then legalMoves state
                else []
        , nodeChildren = []
        }

nextRandom :: Word64 -> (Word64, Word64)
nextRandom seed =
    let x1 = seed `xor` (seed `shiftL` 13)
        x2 = x1 `xor` (x1 `shiftR` 7)
        x3 = x2 `xor` (x2 `shiftL` 17)
    in (x3, x3)

randomIndex :: Int -> Word64 -> (Int, Word64)
randomIndex n seed
    | n <= 0 = error "Cannot select from empty list."
    | otherwise =
        let (value, nextSeed) = nextRandom seed
        in (fromIntegral (value `mod` fromIntegral n), nextSeed)

removeAt :: Int -> [a] -> [a]
removeAt index xs =
    take index xs ++ drop (index + 1) xs

updateNode :: Double -> Node -> Node
updateNode reward node =
    node
        { nodeVisits = nodeVisits node + 1
        , nodeValue = nodeValue node + reward
        }

pieceValue :: PieceType -> Double
pieceValue King = 0.0
pieceValue Queen = 9.0
pieceValue Rook = 5.0
pieceValue Bishop = 3.0
pieceValue Knight = 3.0
pieceValue Pawn = 1.0

materialEvaluation :: GameState -> Color -> Double
materialEvaluation state perspective =
    let board = gameBoard state
        score =
            sum
            [ sign (pieceColor piece) * pieceValue (pieceType piece)
            | square <- [0..63]
            , Just piece <- [board ! square]
            ]
        sign color =
            if color == perspective then 1.0 else -1.0
    in tanh (score / 10.0)

terminalReward :: GameState -> Color -> Double
terminalReward state perspective =
    case gameResult state of
        Checkmate winner ->
            if winner == perspective then 1.0 else -1.0
        Stalemate -> 0.0
        DrawInsufficientMaterial -> 0.0
        DrawFiftyMoveRule -> 0.0
        Ongoing -> materialEvaluation state perspective

uctScore :: Double -> Int -> Int -> Double -> Double
uctScore exploration parentVisits childVisits totalValue
    | childVisits == 0 = 1.0 / 0.0
    | otherwise =
        let exploitation =
                totalValue / fromIntegral childVisits
            explorationTerm =
                exploration
                * sqrt
                    (log (fromIntegral (max 1 parentVisits))
                     / fromIntegral childVisits)
        in exploitation + explorationTerm

explorationConstant :: Double
explorationConstant = sqrt 2.0

selectChild :: Color -> Node -> Node
selectChild rootColor parent =
    maximumBy (comparing score) (nodeChildren parent)
  where
    maximizing =
        activeColor (nodeState parent) == rootColor

    score child
        | nodeVisits child == 0 = 1.0 / 0.0
        | otherwise =
            let visits = nodeVisits child
                exploitation =
                    nodeValue child / fromIntegral visits
                signedExploitation =
                    if maximizing then exploitation else negate exploitation
                exploration =
                    explorationConstant
                    * sqrt
                        (log (fromIntegral (max 1 (nodeVisits parent)))
                         / fromIntegral visits)
            in signedExploitation + exploration

maxRolloutDepth :: Int
maxRolloutDepth = 200

rollout
    :: GameState
    -> Color
    -> Int
    -> Word64
    -> (Double, Word64)
rollout state rootColor depth seed =
    case gameResult state of
        Ongoing ->
            if depth >= maxRolloutDepth
                then (materialEvaluation state rootColor, seed)
                else
                    let moves = legalMoves state
                    in if null moves
                        then (0.0, seed)
                        else
                            let (index, nextSeed) =
                                    randomIndex (length moves) seed
                                selectedMove = moves !! index
                                nextState = applyMove state selectedMove
                            in rollout nextState rootColor (depth + 1) nextSeed
        _ -> (terminalReward state rootColor, seed)

replaceChild :: Node -> Node -> [Node] -> [Node]
replaceChild old new =
    map
        (\child ->
            if nodeMove child == nodeMove old
                then new
                else child)

runSimulation
    :: Color
    -> Node
    -> Word64
    -> (Node, Double, Word64)
runSimulation rootColor node seed =
    case gameResult (nodeState node) of
        result | result /= Ongoing ->
            let reward =
                    terminalReward (nodeState node) rootColor
            in (node, reward, seed)
        _ ->
            if not (null (nodeUntried node))
                then
                    let (index, nextSeed) =
                            randomIndex (length (nodeUntried node)) seed
                        move = nodeUntried node !! index
                        nextState = applyMove (nodeState node) move
                        child = initialNode nextState (Just move)
                        remaining = removeAt index (nodeUntried node)
                        (reward, finalSeed) =
                            rollout nextState rootColor 0 nextSeed
                        updatedChild = updateNode reward child
                        updatedParent =
                            updateNode reward
                                node
                                    { nodeUntried = remaining
                                    , nodeChildren =
                                        nodeChildren node ++ [updatedChild]
                                    }
                    in (updatedParent, reward, finalSeed)
            else if not (null (nodeChildren node))
                then
                    let child = selectChild rootColor node
                        (updatedChild, reward, nextSeed) =
                            runSimulation rootColor child seed
                        updatedChildren =
                            replaceChild
                                child
                                updatedChild
                                (nodeChildren node)
                        updatedParent =
                            updateNode reward
                                node
                                    { nodeChildren = updatedChildren }
                    in (updatedParent, reward, nextSeed)
            else
                let reward =
                        terminalReward (nodeState node) rootColor
                in (updateNode reward node, reward, seed)

search :: Int -> Word64 -> GameState -> SearchResult
search simulations seed state =
    if gameResult state /= Ongoing
        then
            let root = initialNode state Nothing
            in SearchResult
                { bestMove = Nothing
                , totalSimulations = simulations
                , rootVisits = 0
                , candidateStats = []
                }
        else
            let root = initialNode state Nothing
                rootColor = activeColor state
                (finalRoot, _) =
                    searchLoop simulations root seed
                children = nodeChildren finalRoot
                bestChild =
                    if null children
                        then Nothing
                        else
                            let selected =
                                    maximumBy
                                        (comparing nodeVisits)
                                        children
                            in nodeMove selected
                stats =
                    [ (move, nodeVisits child,
                        if nodeVisits child == 0
                            then 0.0
                            else nodeValue child
                                 / fromIntegral (nodeVisits child))
                    | child <- children
                    , Just move <- [nodeMove child]
                    ]
            in SearchResult
                { bestMove = bestChild
                , totalSimulations = simulations
                , rootVisits = nodeVisits finalRoot
                , candidateStats = stats
                }
  where
    searchLoop 0 root currentSeed =
        (root, currentSeed)
    searchLoop n root currentSeed =
        let (updatedRoot, _, nextSeed) =
                runSimulation (activeColor state) root currentSeed
        in searchLoop (n - 1) updatedRoot nextSeed

searchBestMove :: Int -> Word64 -> GameState -> Maybe Move
searchBestMove simulations seed state =
    bestMove (search simulations seed state)
