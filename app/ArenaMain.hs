{-# LANGUAGE OverloadedStrings #-}

module Main where

import Chess.Types
import Chess.Board
import AI.NeuralBridge
import AI.NeuralPUCT
import AI.Arena

import Control.Monad (forM, unless)
import Data.Aeson
import qualified Data.ByteString.Lazy as BL
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.FilePath (takeDirectory)
import Text.Read (readMaybe)

main :: IO ()
main = do
    args <- getArgs
    numberOfGames <- parsePositiveArg args 0 20 "number of games"
    simulations <- parsePositiveArg args 1 25 "simulations per move"
    maxPlies <- parsePositiveArg args 2 500 "maximum plies"
    let incumbentPath = parsePath args 3 "neural_network/checkpoints/initial_model.pt"
        candidatePath = parsePath args 4 "neural_network/checkpoints/candidate_model.pt"
        python = "neural_network/venv/Scripts/python.exe"
        script = "neural_network/inference_server.py"
        output = "neural_network/results/arena_results.json"
        config =
            defaultArenaConfig
                { arenaMaximumPlies = maxPlies
                , arenaSearchConfig =
                    defaultSearchConfig
                        { simulationCount = simulations
                        , explorationFactor = 1.5
                        }
                }

    unless (even numberOfGames) $
        ioError (userError "Use an even number of games for color balance")
    createDirectoryIfMissing True (takeDirectory output)
    putStrLn "================================"
    putStrLn "      ALPHAZERO MODEL ARENA"
    putStrLn "================================"
    putStrLn ("Games: " ++ show numberOfGames)
    putStrLn ("Simulations: " ++ show simulations)
    putStrLn ("Maximum plies: " ++ show maxPlies)
    putStrLn ("Incumbent: " ++ incumbentPath)
    putStrLn ("Candidate: " ++ candidatePath)

    games <-
        withNeuralEngine python script incumbentPath $ \incumbentEngine ->
            withNeuralEngine python script candidatePath $ \candidateEngine ->
                forM [1 .. numberOfGames] $ \gameNumber -> do
                    let color = if odd gameNumber then White else Black
                    putStrLn ("\nGame " ++ show gameNumber)
                    putStrLn ("Candidate color: " ++ show color)
                    game <-
                        playArenaGame
                            (predictPosition incumbentEngine)
                            (predictPosition candidateEngine)
                            config
                            color
                            initialState
                    putStrLn ("Winner: " ++ show (arenaWinner game))
                    putStrLn ("Termination: " ++ arenaTermination game)
                    putStrLn ("Plies: " ++ show (length (arenaMoves game)))
                    return game

    let stats = summarizeArena games
        report =
            object
                [ "incumbent" .= incumbentPath
                , "candidate" .= candidatePath
                , "games_attempted" .= numberOfGames
                , "simulations" .= simulations
                , "maximum_plies" .= maxPlies
                , "wins" .= candidateWins stats
                , "losses" .= candidateLosses stats
                , "draws" .= candidateDraws stats
                , "truncated" .= truncatedGames stats
                , "score" .= candidateScore stats
                , "relative_elo" .= relativeElo stats
                , "games" .=
                    [ object
                        [ "candidate_color" .= show (candidateColor game)
                        , "winner" .= fmap show (arenaWinner game)
                        , "termination" .= arenaTermination game
                        , "truncated" .= arenaTruncated game
                        , "plies" .= length (arenaMoves game)
                        , "final_fen" .= toFEN (arenaFinalState game)
                        ]
                    | game <- games
                    ]
                ]
    BL.writeFile output (encode report)
    putStrLn "\n================================"
    putStrLn "         ARENA SUMMARY"
    putStrLn "================================"
    print stats
    putStrLn ("Candidate score: " ++ show (candidateScore stats))
    putStrLn ("Relative Elo: " ++ show (relativeElo stats))
    putStrLn ("Results saved: " ++ output)

parsePositiveArg :: [String] -> Int -> Int -> String -> IO Int
parsePositiveArg args index fallback description =
    case drop index args of
        [] -> return fallback
        value:_ ->
            case readMaybe value of
                Just number | number > 0 -> return number
                _ -> ioError (userError ("Expected a positive integer for " ++ description))

parsePath :: [String] -> Int -> FilePath -> FilePath
parsePath args index fallback =
    case drop index args of
        path:_ -> path
        [] -> fallback
