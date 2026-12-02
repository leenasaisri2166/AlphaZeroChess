module Main where

import Chess.Board
import Chess.Types
import Chess.Move
import Chess.Rules
import AI.NeuralBridge
import AI.NeuralPUCT

import Data.List (sortOn)
import Data.Ord (Down(..))
import Text.Printf
import Data.Time.Clock

main :: IO ()
main = do
    putStrLn "======================================"
    putStrLn "          ALPHAZERO CHESS AI"
    putStrLn "          NEURAL PUCT SEARCH"
    putStrLn "======================================"
    putStrLn "\nInitial chess position:\n"
    putStrLn (renderBoard initialState)

    let python = "neural_network/venv/Scripts/python.exe"
        script = "neural_network/inference_server.py"
        checkpoint = "neural_network/checkpoints/initial_model.pt"
        config =
            defaultSearchConfig
                { simulationCount = 50
                , explorationFactor = 1.5
                }

    putStrLn "\nStarting Python neural network..."
    withNeuralEngine python script checkpoint $ \engine -> do
        putStrLn "\nNeural engine connected."
        putStrLn "\nStarting neural PUCT search..."
        print config
        start <- getCurrentTime
        result <- neuralSearch engine config initialState
        end <- getCurrentTime
        let elapsed = realToFrac (diffUTCTime end start) :: Double

        putStrLn "\nSearch completed!"
        printf "\nSearch time: %.3f seconds\n" elapsed
        printf "Root visits: %d\n" (neuralRootVisits result)
        printf "Root value: %.6f\n" (neuralRootValue result)
        putStrLn "\nMove statistics:"
        putStrLn "--------------------------------------"
        mapM_
            (\(move, visits, q, prior) ->
                printf "%-8s %-8d %-10.5f %-10.5f\n"
                    (moveToUCI move) visits q prior)
            (sortOn (\(_, visits, _, _) -> Down visits)
                (neuralStatistics result))
        putStrLn "\nVisit-based policy:"
        mapM_
            (\(move, probability) ->
                printf "%-8s %.6f\n" (moveToUCI move) probability)
            (sortOn (Down . snd) (neuralVisitPolicy result))
        printf "\nPolicy sum: %.6f\n"
            (sum (map snd (neuralVisitPolicy result)))

        case neuralBestMove result of
            Nothing -> putStrLn "\nNo legal moves."
            Just move -> do
                putStrLn "\nSelected AI move:"
                putStrLn (moveToUCI move)
                let nextState = applyMove initialState move
                putStrLn "\nBoard after AI move:\n"
                putStrLn (renderBoard nextState)
                putStrLn "\nNext player:"
                print (activeColor nextState)

    putStrLn "\nNeural PUCT execution completed."
