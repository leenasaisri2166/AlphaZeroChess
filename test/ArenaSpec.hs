module Main where

import Chess.Types
import Chess.Board
import Chess.Move
import Chess.Rules
import AI.NeuralBridge
import AI.NeuralPUCT
import AI.Arena

import Control.Monad (unless)

assert :: String -> Bool -> IO ()
assert name condition = do
    unless condition $
        error ("FAILED: " ++ name)
    putStrLn ("[PASS] " ++ name)

mockEvaluator :: NeuralEvaluator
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
    putStrLn "\nARENA TESTS\n"

    let stats = ArenaStats 6 2 2 0
    assert "Candidate score is 70 percent"
        (case candidateScore stats of
            Just score -> abs (score - 0.7) < 1e-8
            Nothing -> False)
    assert "Equal performance gives 50 percent"
        (candidateScore (ArenaStats 5 5 0 0) == Just 0.5)
    assert "Draw-only matches give 50 percent"
        (candidateScore (ArenaStats 0 0 10 0) == Just 0.5)
    assert "Truncated games excluded from score"
        (candidateScore (ArenaStats 2 0 0 8) == Just 1.0)
    assert "No completed games has undefined score"
        (candidateScore (ArenaStats 0 0 0 10) == Nothing)
    assert "Equal score gives zero relative Elo"
        (relativeElo (ArenaStats 5 5 0 0) == Just 0.0)
    assert "Perfect score has no finite Elo estimate"
        (relativeElo (ArenaStats 10 0 0 0) == Nothing)

    let config =
            defaultArenaConfig
                { arenaMaximumPlies = 4
                , arenaSearchConfig = defaultSearchConfig { simulationCount = 2 }
                }
    game <- playArenaGame mockEvaluator mockEvaluator config White initialState
    assert "Arena respects maximum plies" (length (arenaMoves game) <= 4)
    assert "Unfinished game is truncated" (arenaTruncated game)
    assert "Truncated games are excluded from score"
        (candidateScore (summarizeArena [game]) == Nothing)

    case parseFEN "7k/6Q1/5K2/8/8/8/8/8 b - - 0 1" of
        Left err -> error err
        Right state -> do
            terminalGame <-
                playArenaGame mockEvaluator mockEvaluator config White state
            assert "Checkmate winner detected"
                (arenaWinner terminalGame == Just White)
            assert "Candidate win counted correctly"
                (candidateWins (summarizeArena [terminalGame]) == 1)
            assert "Terminal position needs no moves"
                (null (arenaMoves terminalGame))

    putStrLn "\nAll arena tests passed!"
