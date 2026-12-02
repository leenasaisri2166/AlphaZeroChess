module Main where

import Chess.Board
import AI.NeuralBridge
import AI.NeuralPUCT
import AI.SelfPlay

import Control.Monad (forM)
import Data.Time.Clock (diffUTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (getPOSIXTime)
import Data.Word (Word64)
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.FilePath (takeDirectory)
import System.Random (randomIO)
import Text.Printf (printf)
import Text.Read (readMaybe)

main :: IO ()
main = do
    args <- getArgs
    numberOfGames <- parsePositiveArg args 0 2 "number of games"
    simulations <- parsePositiveArg args 1 25 "simulations per move"
    maxPlies <- parsePositiveArg args 2 200 "maximum plies"
    let python = "neural_network/venv/Scripts/python.exe"
        script = "neural_network/inference_server.py"
        checkpoint =
            case drop 3 args of
                path:_ -> path
                [] -> "neural_network/checkpoints/initial_model.pt"
        output = "neural_network/data/selfplay.jsonl"
        config =
            defaultSelfPlayConfig
                { maximumPlies = maxPlies
                , selfPlaySearchConfig =
                    defaultSearchConfig
                        { simulationCount = simulations
                        , explorationFactor = 1.5
                        }
                }

    createDirectoryIfMissing True (takeDirectory output)
    putStrLn "======================================"
    putStrLn "       ALPHAZERO SELF-PLAY ENGINE"
    putStrLn "======================================"
    putStrLn ("Games: " ++ show numberOfGames)
    putStrLn ("Simulations: " ++ show simulations)
    putStrLn ("Maximum plies: " ++ show maxPlies)
    putStrLn ("Checkpoint: " ++ checkpoint)

    timestamp <- getPOSIXTime
    runNonce <- randomIO :: IO Word64
    let runId =
            show (round (timestamp * 1000000) :: Integer)
                ++ "-" ++ show runNonce

    start <- getCurrentTime
    results <-
        withNeuralEngine python script checkpoint $ \engine ->
            forM [1 .. numberOfGames] $ \gameNumber -> do
                putStrLn ("\nStarting game " ++ show gameNumber)
                seed <- randomIO :: IO Int
                let gameId = runId ++ "-game-" ++ show gameNumber
                putStrLn ("Game ID: " ++ gameId)
                putStrLn ("Random seed: " ++ show seed)
                game <- playGame engine config seed
                let samples = gameSamples game
                writeGameSamples output gameId game
                putStrLn "\nGame completed."
                putStrLn ("Outcome: " ++ show (gameOutcome game))
                putStrLn ("Total plies: " ++ show (length (gameMoves game)))
                putStrLn ("Training samples: " ++ show (length samples))
                putStrLn "\nFinal board:"
                putStrLn (renderBoard (gameFinalState game))
                return (gameOutcome game, length samples)
    end <- getCurrentTime

    let totalSamples = sum (map snd results)
        completedGames =
            length [() | (outcome, _) <- results, outcome /= TruncatedGame]
        elapsed = realToFrac (diffUTCTime end start) :: Double
    putStrLn "\n======================================"
    putStrLn "          SELF-PLAY SUMMARY"
    putStrLn "======================================"
    putStrLn ("Games attempted: " ++ show numberOfGames)
    putStrLn ("Completed games: " ++ show completedGames)
    putStrLn ("Truncated games: " ++ show (numberOfGames - completedGames))
    putStrLn ("Training samples generated: " ++ show totalSamples)
    printf "Total time: %.3f seconds\n" elapsed
    putStrLn ("Dataset: " ++ output)

parsePositiveArg :: [String] -> Int -> Int -> String -> IO Int
parsePositiveArg args index fallback description =
    case drop index args of
        [] -> return fallback
        value:_ ->
            case readMaybe value of
                Just number | number > 0 -> return number
                _ -> ioError (userError ("Expected a positive integer for " ++ description))
