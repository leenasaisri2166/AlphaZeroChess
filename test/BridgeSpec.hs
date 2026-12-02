module Main where

import Chess.Board
import Chess.Types
import Chess.Move
import Chess.Rules
import AI.NeuralBridge

import Control.Monad (unless)

assert :: String -> Bool -> IO ()
assert name condition = do
    unless condition $
        error ("FAILED: " ++ name)
    putStrLn ("[PASS] " ++ name)

main :: IO ()
main = do
    let python = "neural_network/venv/Scripts/python.exe"
        script = "neural_network/inference_server.py"
        checkpoint = "neural_network/checkpoints/initial_model.pt"

    withNeuralEngine python script checkpoint $ \engine -> do
        prediction <- predictPosition engine initialState
        let policy = neuralPolicy prediction
            value = neuralValue prediction

        assert "20 legal moves returned" (length policy == 20)
        assert "Policy probabilities sum to one"
            (abs (sum (map snd policy) - 1) < 0.000001)
        assert "Value is between -1 and 1" (value >= -1 && value <= 1)
        assert "All predicted moves are legal"
            (all (\(move, _) -> move `elem` legalMoves initialState) policy)

        let e2e4 =
                case [move | move <- legalMoves initialState, moveToUCI move == "e2e4"] of
                    move:_ -> move
                    [] -> error "Haskell engine did not generate e2e4"
            nextState = applyMove initialState e2e4
        nextPrediction <- predictPosition engine nextState
        assert "Inference after e2e4" (length (neuralPolicy nextPrediction) == 20)
        assert "UCI move conversion" (moveToUCI e2e4 == "e2e4")

        let specialPositions =
                [ ("Castling", "r3k2r/8/8/8/8/8/8/R3K2R w KQkq - 0 1")
                , ("En passant", "4k3/8/8/3pP3/8/8/8/4K3 w - d6 0 1")
                , ("Promotion", "4k3/P7/8/8/8/8/8/4K3 w - - 0 1")
                ]

        mapM_
            (\(name, fen) ->
                case parseFEN fen of
                    Left err -> error err
                    Right state -> do
                        result <- predictPosition engine state
                        assert (name ++ " legal move agreement")
                            (length (neuralPolicy result) == length (legalMoves state)))
            specialPositions

        case parseFEN "7k/6Q1/5K2/8/8/8/8/8 b - - 0 1" of
            Left err -> error err
            Right state -> do
                result <- predictPosition engine state
                assert "Checkmate has no policy moves" (null (neuralPolicy result))
                assert "Checkmate value is -1" (neuralValue result == -1)

    putStrLn "\nAll Haskell neural bridge tests passed!"
