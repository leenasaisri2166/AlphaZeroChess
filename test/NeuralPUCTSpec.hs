module Main where

import Chess.Board
import Chess.Types
import Chess.Move
import Chess.Rules
import AI.NeuralBridge
import AI.NeuralPUCT

import Control.Monad (unless)
import Data.IORef

assert :: String -> Bool -> IO ()
assert name condition = do
    unless condition $
        error ("FAILED: " ++ name)
    putStrLn ("[PASS] " ++ name)

mockEvaluator :: GameState -> IO NeuralPrediction
mockEvaluator state = do
    let moves = legalMoves state
        count = fromIntegral (length moves)
        policy =
            if null moves
                then []
                else [(move, 1 / count) | move <- moves]
    return NeuralPrediction
        { neuralPolicy = policy
        , neuralValue = 0
        }

main :: IO ()
main = do
    putStrLn "\nNEURAL PUCT TESTS\n"

    let config =
            defaultSearchConfig
                { simulationCount = 50 }
        root = createNeuralNode initialState Nothing 1

    assert "Root starts with zero visits" (nnVisits root == 0)
    assert "Root starts unexpanded" (not (nnExpanded root))

    let score = neuralPUCTScore 1.5 0.5 0.2 100 4
    assert "PUCT formula is correct" (abs (score - 1.1) < 0.000001)

    result <- neuralSearchWith mockEvaluator config initialState
    assert "Search completes 50 simulations" (neuralRootVisits result == 50)
    assert "All 20 root moves are represented" (length (neuralStatistics result) == 20)
    assert "Selected move is legal"
        (case neuralBestMove result of
            Nothing -> False
            Just move -> move `elem` legalMoves initialState)

    let totalVisits = sum [visits | (_, visits, _, _) <- neuralStatistics result]
    assert "Child visits sum to root visits" (totalVisits == neuralRootVisits result)
    let totalProbability = sum (map snd (neuralVisitPolicy result))
    assert "Visit policy sums to one" (abs (totalProbability - 1) < 0.000001)
    assert "Mock network root value is zero"
        (abs (neuralRootValue result) < 0.000001)

    secondResult <- neuralSearchWith mockEvaluator config initialState
    assert "Deterministic search results"
        (neuralStatistics result == neuralStatistics secondResult)

    let positiveEvaluator state = do
            prediction <- mockEvaluator state
            return prediction { neuralValue = 0.8 }
        singleSimulation = config { simulationCount = 1 }
    perspectiveResult <-
        neuralSearchWith positiveEvaluator singleSimulation initialState
    assert "Child value is negated for parent"
        (abs (neuralRootValue perspectiveResult + 0.8) < 0.000001)

    case parseFEN "7k/6Q1/5K2/8/8/8/8/8 b - - 0 1" of
        Left err -> error err
        Right state -> do
            terminal <- neuralSearchWith mockEvaluator config state
            assert "Checkmate returns no move" (neuralBestMove terminal == Nothing)
            assert "Checkmate value is minus one" (neuralRootValue terminal == -1)
            assert "Terminal search has zero visits" (neuralRootVisits terminal == 0)

    counter <- newIORef (0 :: Int)
    let countingEvaluator state = do
            modifyIORef' counter (+1)
            mockEvaluator state
    _ <- neuralSearchWith countingEvaluator config initialState
    calls <- readIORef counter
    assert "Inference calls are bounded" (calls >= 1 && calls <= 51)

    putStrLn "\nTesting actual neural network...\n"
    let python = "neural_network/venv/Scripts/python.exe"
        script = "neural_network/inference_server.py"
        checkpoint = "neural_network/checkpoints/initial_model.pt"
    withNeuralEngine python script checkpoint $ \engine -> do
        actualResult <-
            neuralSearch engine (config { simulationCount = 10 }) initialState
        assert "Actual neural search completes"
            (neuralRootVisits actualResult == 10)
        assert "Actual network returns legal move"
            (case neuralBestMove actualResult of
                Nothing -> False
                Just move -> move `elem` legalMoves initialState)
        assert "Actual root value is bounded"
            (neuralRootValue actualResult >= -1
                && neuralRootValue actualResult <= 1)
        assert "Actual policy is normalized"
            (abs (sum (map snd (neuralVisitPolicy actualResult)) - 1)
                < 0.000001)

    putStrLn "\nAll Neural PUCT tests passed!"
