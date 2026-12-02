module Main where

import Chess.Board
import Chess.Types
import Chess.Move
import Chess.Rules
import AI.MCTS

import Control.Monad (unless)

assert :: String -> Bool -> IO ()
assert name condition =
    unless condition $
        error ("TEST FAILED: " ++ name)

main :: IO ()
main = do
    putStrLn "\nRunning MCTS tests...\n"

    let root = initialNode initialState Nothing

    assert "Root node has zero visits"
        (nodeVisits root == 0)

    assert "Root has 20 unexplored moves"
        (length (nodeUntried root) == 20)

    let score = uctScore 1.414 100 10 5.0
    assert "UCT score is positive"
        (score > 0)

    let (updatedRoot, _, _) =
            runSimulation White root 12345

    assert "Root visits increase"
        (nodeVisits updatedRoot == 1)

    assert "A child is created"
        (length (nodeChildren updatedRoot) == 1)

    let result1 = search 100 12345 initialState
        result2 = search 100 12345 initialState

    assert "Search executes 100 simulations"
        (totalSimulations result1 == 100)

    assert "Root records 100 visits"
        (rootVisits result1 == 100)

    assert "Same seed produces same result"
        (bestMove result1 == bestMove result2)

    assert "Selected move is legal"
        (case bestMove result1 of
            Nothing -> False
            Just move -> move `elem` legalMoves initialState)

    assert "Search produces candidate statistics"
        (not (null (candidateStats result1)))

    case parseFEN "7k/6Q1/5K2/8/8/8/8/8 b - - 0 1" of
        Left err -> error err
        Right terminalState -> do
            let terminalResult =
                    search 50 12345 terminalState

            assert "Terminal position has no move"
                (bestMove terminalResult == Nothing)

            assert "Terminal search does not simulate"
                (rootVisits terminalResult == 0)

    putStrLn "\nAll MCTS tests passed!"
