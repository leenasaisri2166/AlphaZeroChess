module Main where

import Chess.Types
import Chess.Board
import Chess.Move
import Chess.Rules
import AI.NeuralBridge
import AI.NeuralPUCT
import AI.SelfPlay

import Control.Exception (finally)
import Control.Monad (unless)
import Data.Aeson (Value, eitherDecode)
import Data.Array ((!))
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BL8
import Data.IORef
import Data.List (isInfixOf)
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO (hClose, openTempFile)
import System.Random (mkStdGen)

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
    putStrLn "\nSELF-PLAY TESTS\n"

    assert "White win gives White +1" (outcomeValue (Winner White) White == 1)
    assert "White win gives Black -1" (outcomeValue (Winner White) Black == -1)
    assert "Draw gives zero" (outcomeValue (DrawGame "Test") White == 0)

    let moves = take 2 (legalMoves initialState)
    case moves of
        [first, second] -> do
            let statistics =
                    [ (first, 30, 0.1, 0.5)
                    , (second, 10, 0.2, 0.5)
                    ]
                policy = temperaturePolicy 1 statistics
                greedy = temperaturePolicy 0 statistics
            assert "Temperature policy normalized"
                (abs (sum (map snd policy) - 1) < 0.000001)
            assert "Temperature one uses visit ratio"
                (lookup first policy == Just 0.75)
            assert "Temperature zero selects best move"
                (lookup first greedy == Just 1)
            generator <- newIORef (mkStdGen 42)
            selected <- sampleMove generator greedy
            assert "Sampling selects positive probability move"
                (selected == first)
        _ -> error "Initial legal move list unexpectedly short"

    let fen1 = "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1"
        fen2 = "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 4 3"
    case (parseFEN fen1, parseFEN fen2) of
        (Right firstState, Right secondState) ->
            assert "Repetition ignores move counters"
                (repetitionKey firstState == repetitionKey secondState)
        _ -> error "Could not parse repetition test positions"

    let config =
            defaultSelfPlayConfig
                { maximumPlies = 6
                , selfPlaySearchConfig = defaultSearchConfig { simulationCount = 5 }
                }
    game <- playGameWith mockEvaluator config 42 initialState
    assert "Self-play respects maximum game length" (length (gameMoves game) <= 6)
    assert "Unfinished game marked truncated" (gameOutcome game == TruncatedGame)
    assert "Truncated games excluded from training" (null (gameSamples game))

    case parseFEN "7k/6Q1/5K2/8/8/8/8/8 b - - 0 1" of
        Left err -> error err
        Right state -> do
            terminalGame <- playGameWith mockEvaluator config 42 state
            assert "Checkmate winner recognized" (gameOutcome terminalGame == Winner White)
            assert "Terminal game has no moves" (null (gameMoves terminalGame))

            let cycleEvaluator position = do
                    let legal = legalMoves position
                        wanted =
                            case activeColor position of
                                White ->
                                    if gameBoard position ! 6 == Just (Piece White Knight)
                                        then "g1f3"
                                        else "f3g1"
                                Black ->
                                    if gameBoard position ! 62 == Just (Piece Black Knight)
                                        then "g8f6"
                                        else "f6g8"
                        chosen =
                            case [move | move <- legal, moveToUCI move == wanted] of
                                move:_ -> move
                                [] -> error ("Expected repetition move is illegal: " ++ wanted)
                    return NeuralPrediction
                        { neuralPolicy =
                            [(move, if move == chosen then 1 else 0) | move <- legal]
                        , neuralValue = 0
                        }
                repetitionConfig =
                    defaultSelfPlayConfig
                        { openingTemperature = 0
                        , openingPlies = 0
                        , noiseWeight = 0
                        , maximumPlies = 20
                        , selfPlaySearchConfig = defaultSearchConfig { simulationCount = 1 }
                        }
            repetitionGame <-
                playGameWith cycleEvaluator repetitionConfig 42 initialState
            assert "Threefold repetition ends self-play"
                (gameOutcome repetitionGame == DrawGame "Threefold repetition")
            assert "Threefold repetition ends after two knight cycles"
                (length (gameMoves repetitionGame) == 8)

    case parseFEN "7k/8/5KQ1/8/8/8/8/8 w - - 0 1" of
        Left err -> error err
        Right state -> do
            let winningEvaluator position = do
                    let legal = legalMoves position
                        winningMoves =
                            [ move
                            | move <- legal
                            , gameResult (applyMove position move)
                                == Checkmate (activeColor position)
                            ]
                        chosen =
                            case winningMoves of
                                move:_ -> move
                                [] ->
                                    case legal of
                                        move:_ -> move
                                        [] -> error "Mate test position has no legal moves"
                    return NeuralPrediction
                        { neuralPolicy =
                            [(move, if move == chosen then 1 else 0) | move <- legal]
                        , neuralValue = 0
                        }
                mateConfig =
                    config
                        { noiseWeight = 0
                        , maximumPlies = 2
                        }
            completedGame <- playGameWith winningEvaluator mateConfig 42 state
            assert "Self-play can finish by checkmate"
                (gameOutcome completedGame == Winner White)
            assert "Completed game generates samples"
                (not (null (gameSamples completedGame)))
            assert "Winning player receives +1 target"
                (all ((== 1) . sampleValue) (gameSamples completedGame))
            assert "Training policies are normalized"
                (all
                    (\sample ->
                        abs (sum (map snd (samplePolicy sample)) - 1) < 0.000001)
                    (gameSamples completedGame))
            tempDirectory <- getTemporaryDirectory
            (tempPath, tempHandle) <- openTempFile tempDirectory "alphazero-selfplay.jsonl"
            hClose tempHandle
            (do
                writeGameSamples tempPath "unit-run-game-1" completedGame
                contents <- BL.readFile tempPath
                let decodedSamples =
                        map (eitherDecode :: BL.ByteString -> Either String Value)
                            (filter (not . BL.null) (BL.split 10 contents))
                assert "Completed samples serialize as JSONL"
                    (length decodedSamples == length (gameSamples completedGame)
                        && all isDecoded decodedSamples)
                assert "JSONL contains game and ply provenance"
                    ("\"game_id\":\"unit-run-game-1\"" `isInfixOf` BL8.unpack contents
                        && "\"ply\":0" `isInfixOf` BL8.unpack contents))
                `finally` removeFile tempPath

    putStrLn "\nAll self-play tests passed!"
  where
    isDecoded (Right _) = True
    isDecoded (Left _) = False
