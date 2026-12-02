module Main where

import Chess.Board
import Chess.Types
import Chess.Move
import Chess.Rules
import Chess.Attack

import Data.Array (bounds, (!))
import Control.Monad (unless)

assert :: String -> Bool -> IO ()
assert message condition =
    unless condition $
        error ("TEST FAILED: " ++ message)

main :: IO ()
main = do
    putStrLn "\nRunning chess engine tests...\n"

    assert "Board contains 64 squares"
        (bounds (gameBoard initialState) == (0, 63))

    case parseFEN (toFEN initialState) of
        Left _ -> error "FEN round-trip failed."
        Right restored ->
            assert "FEN round-trip" (restored == initialState)

    assert "Initial position has 20 legal moves"
        (length (legalMoves initialState) == 20)

    assert "White king not in check"
        (not (isInCheck (gameBoard initialState) White))

    let e2 = 12
        e4 = 28

    assert "e2-e4 is legal"
        (any (\m -> fromSquare m == e2 && toSquare m == e4)
             (legalMoves initialState))

    let e2e4Moves =
            [m | m <- legalMoves initialState,
                 fromSquare m == e2,
                 toSquare m == e4]
        e2e4 =
            case e2e4Moves of
                [] -> error "e2-e4 move was not generated."
                move:_ -> move
        afterMove = applyMove initialState e2e4

    assert "Turn changes after move"
        (activeColor afterMove == Black)

    assert "Pawn reaches e4"
        (gameBoard afterMove ! e4 == Just (Piece White Pawn))

    assert "Original state remains unchanged"
        (gameBoard initialState ! e2 == Just (Piece White Pawn))

    assert "Black has 20 replies after e4"
        (length (legalMoves afterMove) == 20)

    assert "Initial game is ongoing"
        (gameResult initialState == Ongoing)

    case parseFEN "7k/6Q1/5K2/8/8/8/8/8 b - - 0 1" of
        Left err -> error err
        Right state ->
            assert "Checkmate detection"
                (gameResult state == Checkmate White)

    case parseFEN "7k/5K2/6Q1/8/8/8/8/8 b - - 0 1" of
        Left err -> error err
        Right state ->
            assert "Stalemate detection"
                (gameResult state == Stalemate)

    case parseFEN "r3k2r/8/8/8/8/8/8/R3K2R w KQkq - 0 1" of
        Left err -> error err
        Right state ->
            let castleMoves = [m | m <- legalMoves state,
                                   moveFlag m `elem` [KingSideCastle, QueenSideCastle]]
            in do
                assert "Kingside castling is legal"
                    (any (\m -> moveFlag m == KingSideCastle) castleMoves)
                assert "Queenside castling is legal"
                    (any (\m -> moveFlag m == QueenSideCastle) castleMoves)

    case parseFEN "8/8/8/3pP3/8/8/8/4K2k w - d6 0 1" of
        Left err -> error err
        Right state ->
            assert "En passant is legal"
                (any (\m -> moveFlag m == EnPassant
                         && fromSquare m == 36
                         && toSquare m == 43)
                     (legalMoves state))

    case parseFEN "7k/P7/8/8/8/8/8/7K w - - 0 1" of
        Left err -> error err
        Right state ->
            let promotions =
                    [promotion m | m <- legalMoves state,
                                   isPromotion m,
                                   fromSquare m == 48,
                                   toSquare m == 56]
            in assert "Pawn promotes to four piece types"
                (length promotions == 4
                 && promotions ==
                    [Just Queen, Just Rook, Just Bishop, Just Knight])

    putStrLn "\nAll chess engine tests passed!"
