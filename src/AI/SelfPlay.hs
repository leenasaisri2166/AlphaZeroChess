{-# LANGUAGE OverloadedStrings #-}

module AI.SelfPlay
    ( SelfPlayConfig(..)
    , SelfPlayOutcome(..)
    , TrainingSample(..)
    , SelfPlayGame(..)
    , defaultSelfPlayConfig
    , temperaturePolicy
    , sampleMove
    , repetitionKey
    , outcomeValue
    , playGameWith
    , playGame
    , writeTrainingSamples
    , writeGameSamples
    ) where

import Chess.Types
import Chess.Board
import Chess.Move
import Chess.Rules
import AI.NeuralBridge
import AI.NeuralPUCT

import Control.Monad (replicateM, unless)
import Data.Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.ByteString.Lazy.Char8 as BL
import Data.IORef
import Data.List (maximumBy)
import Data.Ord (comparing)
import qualified Data.Map.Strict as Map
import System.IO
import System.Random

data SelfPlayConfig = SelfPlayConfig
    { selfPlaySearchConfig :: NeuralSearchConfig
    , openingTemperature :: Double
    , openingPlies :: Int
    , dirichletAlpha :: Double
    , noiseWeight :: Double
    , maximumPlies :: Int
    } deriving (Show)

defaultSelfPlayConfig :: SelfPlayConfig
defaultSelfPlayConfig =
    SelfPlayConfig
        { selfPlaySearchConfig =
            defaultSearchConfig
                { simulationCount = 25
                , explorationFactor = 1.5
                }
        , openingTemperature = 1.0
        , openingPlies = 30
        , dirichletAlpha = 0.3
        , noiseWeight = 0.25
        , maximumPlies = 200
        }

data SelfPlayOutcome
    = Winner Color
    | DrawGame String
    | TruncatedGame
    deriving (Show, Eq)

data TrainingSample = TrainingSample
    { sampleFEN :: String
    , samplePolicy :: [(Move, Double)]
    , sampleValue :: Double
    } deriving (Show)

instance ToJSON TrainingSample where
    toJSON sample =
        object
            [ "fen" .= sampleFEN sample
            , "policy" .= object
                [ Key.fromString (moveToUCI move) .= probability
                | (move, probability) <- samplePolicy sample
                ]
            , "value" .= sampleValue sample
            ]

data SelfPlayGame = SelfPlayGame
    { gameOutcome :: SelfPlayOutcome
    , gameMoves :: [Move]
    , gameSamples :: [TrainingSample]
    , gameFinalState :: GameState
    } deriving (Show)

data Experience = Experience
    { experienceFEN :: String
    , experienceColor :: Color
    , experiencePolicy :: [(Move, Double)]
    }

randomUnit :: IORef StdGen -> IO Double
randomUnit generator =
    atomicModifyIORef' generator $ \current ->
        let (value, next) = randomR (1e-12, 1.0 :: Double) current
        in (next, value)

sampleNormal :: IORef StdGen -> IO Double
sampleNormal generator = do
    u1 <- randomUnit generator
    u2 <- randomUnit generator
    return (sqrt (-2 * log u1) * cos (2 * pi * u2))

sampleGamma :: IORef StdGen -> Double -> IO Double
sampleGamma generator alpha
    | alpha <= 0 =
        ioError (userError "Gamma alpha must be positive")
    | alpha < 1 = do
        value <- sampleGamma generator (alpha + 1)
        u <- randomUnit generator
        return (value * u ** (1 / alpha))
    | otherwise = loop
  where
    d = alpha - 1 / 3
    c = 1 / sqrt (9 * d)
    loop = do
        x <- sampleNormal generator
        let base = 1 + c * x
        if base <= 0
            then loop
            else do
                let v = base ** 3
                u <- randomUnit generator
                if u < 1 - 0.0331 * x ** 4
                    || log u < 0.5 * x * x + d * (1 - v + log v)
                    then return (d * v)
                    else loop

sampleDirichlet :: IORef StdGen -> Int -> Double -> IO [Double]
sampleDirichlet generator count alpha = do
    samples <- replicateM count (sampleGamma generator alpha)
    let total = sum samples
    if total <= 0
        then return (replicate count (1 / fromIntegral count))
        else return (map (/ total) samples)

addRootNoise
    :: IORef StdGen
    -> SelfPlayConfig
    -> NeuralPrediction
    -> IO NeuralPrediction
addRootNoise generator config prediction
    | null policy = return prediction
    | noiseWeight config == 0 = return prediction
    | otherwise = do
        noise <- sampleDirichlet generator (length policy) (dirichletAlpha config)
        let epsilon = noiseWeight config
            mixed =
                zipWith
                    (\(move, prior) eta ->
                        (move, (1 - epsilon) * prior + epsilon * eta))
                    policy
                    noise
            total = sum (map snd mixed)
        return prediction
            { neuralPolicy = [(move, probability / total) | (move, probability) <- mixed] }
  where
    policy = neuralPolicy prediction

temperaturePolicy
    :: Double
    -> [(Move, Int, Double, Double)]
    -> [(Move, Double)]
temperaturePolicy temperature statistics
    | null statistics = []
    | temperature <= 0 =
        let (best, _, _, _) = maximumBy (comparing (\(_, visits, _, _) -> visits)) statistics
        in [(move, if move == best then 1 else 0) | (move, _, _, _) <- statistics]
    | maxVisits == 0 =
        [(move, 1 / fromIntegral (length statistics)) | (move, _, _, _) <- statistics]
    | otherwise =
        let weights =
                [ (move, (fromIntegral visits / fromIntegral maxVisits) ** (1 / temperature))
                | (move, visits, _, _) <- statistics
                ]
            total = sum (map snd weights)
        in [(move, weight / total) | (move, weight) <- weights]
  where
    maxVisits = maximum (0 : [visits | (_, visits, _, _) <- statistics])

sampleMove :: IORef StdGen -> [(Move, Double)] -> IO Move
sampleMove generator policy = do
    let positive = filter ((> 0) . snd) policy
        total = sum (map snd positive)
    unless (not (null positive) && total > 0) $
        ioError (userError "Cannot sample empty policy")
    u <- randomUnit generator
    return (choose (u * total) positive)
  where
    choose _ [(move, _)] = move
    choose target ((move, probability):rest)
        | target <= probability = move
        | otherwise = choose (target - probability) rest
    choose _ [] = error "Invalid sampling distribution"

repetitionKey :: GameState -> String
repetitionKey state =
    case words (toFEN state) of
        board : turn : rights : ep : _ ->
            unwords [board, turn, rights, effectiveEP ep]
        _ -> error "Invalid FEN representation"
  where
    effectiveEP ep
        | any (\move -> moveFlag move == EnPassant) (legalMoves state) = ep
        | otherwise = "-"

detectOutcome
    :: SelfPlayConfig
    -> Int
    -> Map.Map String Int
    -> GameState
    -> Maybe SelfPlayOutcome
detectOutcome config ply history state =
    case gameResult state of
        Checkmate winner -> Just (Winner winner)
        Stalemate -> Just (DrawGame "Stalemate")
        DrawInsufficientMaterial -> Just (DrawGame "Insufficient material")
        DrawFiftyMoveRule -> Just (DrawGame "Fifty-move rule")
        Ongoing
            | repetitions >= 3 -> Just (DrawGame "Threefold repetition")
            | ply >= maximumPlies config -> Just TruncatedGame
            | otherwise -> Nothing
  where
    repetitions = Map.findWithDefault 0 (repetitionKey state) history

outcomeValue :: SelfPlayOutcome -> Color -> Double
outcomeValue outcome color =
    case outcome of
        Winner winner -> if winner == color then 1 else -1
        DrawGame _ -> 0
        TruncatedGame -> 0

finalizeSamples :: SelfPlayOutcome -> [Experience] -> [TrainingSample]
finalizeSamples TruncatedGame _ = []
finalizeSamples outcome experiences =
    [ TrainingSample
        { sampleFEN = experienceFEN experience
        , samplePolicy = experiencePolicy experience
        , sampleValue = outcomeValue outcome (experienceColor experience)
        }
    | experience <- experiences
    ]

playGameWith
    :: NeuralEvaluator
    -> SelfPlayConfig
    -> Int
    -> GameState
    -> IO SelfPlayGame
playGameWith evaluator config seed start = do
    let valid number = not (isNaN number || isInfinite number)
    unless
        (maximumPlies config > 0
            && openingPlies config >= 0
            && valid (openingTemperature config)
            && openingTemperature config >= 0
            && valid (dirichletAlpha config)
            && dirichletAlpha config > 0
            && valid (noiseWeight config)
            && noiseWeight config >= 0
            && noiseWeight config <= 1) $
        ioError (userError "Invalid self-play configuration")

    generator <- newIORef (mkStdGen seed)
    let history = Map.singleton (repetitionKey start) 1
    gameLoop generator 0 start history [] []
  where
    gameLoop generator ply state history moves experiences =
        case detectOutcome config ply history state of
            Just outcome ->
                return SelfPlayGame
                    { gameOutcome = outcome
                    , gameMoves = reverse moves
                    , gameSamples = finalizeSamples outcome (reverse experiences)
                    , gameFinalState = state
                    }
            Nothing -> do
                let rootEvaluator position = do
                        prediction <- evaluator position
                        addRootNoise generator config prediction
                result <-
                    neuralSearchWithRoot
                        rootEvaluator
                        evaluator
                        (selfPlaySearchConfig config)
                        state
                let temperature =
                        if ply < openingPlies config
                            then openingTemperature config
                            else 0
                    selectionPolicy = temperaturePolicy temperature (neuralStatistics result)
                    trainingPolicy = neuralVisitPolicy result
                move <- sampleMove generator selectionPolicy
                unless (move `elem` legalMoves state) $
                    ioError (userError "Illegal self-play move")
                let experience =
                        Experience
                            { experienceFEN = toFEN state
                            , experienceColor = activeColor state
                            , experiencePolicy = trainingPolicy
                            }
                    nextState = applyMove state move
                    nextHistory =
                        Map.insertWith (+) (repetitionKey nextState) 1 history
                putStrLn
                    ("Ply " ++ show (ply + 1)
                        ++ " | " ++ show (activeColor state)
                        ++ " | Move: " ++ moveToUCI move
                        ++ " | Root value: " ++ show (neuralRootValue result))
                gameLoop
                    generator
                    (ply + 1)
                    nextState
                    nextHistory
                    (move : moves)
                    (experience : experiences)

playGame :: NeuralEngine -> SelfPlayConfig -> Int -> IO SelfPlayGame
playGame engine config seed =
    playGameWith (predictPosition engine) config seed initialState

writeTrainingSamples :: FilePath -> [TrainingSample] -> IO ()
writeTrainingSamples path samples =
    withBinaryFile path AppendMode $ \handle ->
        mapM_ (\sample -> BL.hPutStrLn handle (encode sample)) samples

writeGameSamples :: FilePath -> String -> SelfPlayGame -> IO ()
writeGameSamples path gameId game =
    withBinaryFile path AppendMode $ \handle ->
        mapM_
            (\(ply, sample) ->
                BL.hPutStrLn handle $
                    encode $
                        object
                            [ "game_id" .= gameId
                            , "ply" .= ply
                            , "fen" .= sampleFEN sample
                            , "policy" .= object
                                [ Key.fromString (moveToUCI move) .= probability
                                | (move, probability) <- samplePolicy sample
                                ]
                            , "value" .= sampleValue sample
                            ])
            (zip [0 :: Int ..] (gameSamples game))
