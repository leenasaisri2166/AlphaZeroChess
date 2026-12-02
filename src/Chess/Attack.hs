module Chess.Attack
    ( isSquareAttacked
    , isInCheck
    ) where

import Chess.Types
import Data.Array ((!))

fileOf :: Square -> Int
fileOf s = s `mod` 8

rankOf :: Square -> Int
rankOf s = s `div` 8

inside :: Int -> Int -> Bool
inside f r = f >= 0 && f < 8 && r >= 0 && r < 8

kingSquare :: Board -> Color -> Maybe Square
kingSquare board color =
    case [ s | s <- [0..63], board ! s == Just (Piece color King) ] of
        (s:_) -> Just s
        [] -> Nothing

isSquareAttacked :: Board -> Square -> Color -> Bool
isSquareAttacked board target attacker =
    any attacks [0..63]
  where
    attacks source =
        case board ! source of
            Nothing -> False
            Just piece
                | pieceColor piece /= attacker -> False
                | otherwise -> attacksWith source (pieceType piece)

    attacksWith source kind =
        let df = fileOf target - fileOf source
            dr = rankOf target - rankOf source
            sameDiagonal = abs df == abs dr
            sameLine = df == 0 || dr == 0
            clearPath =
                let stepF = signum df
                    stepR = signum dr
                    walk f r =
                        if f == fileOf target && r == rankOf target
                            then True
                        else if not (inside f r)
                            then False
                        else
                            board ! (r * 8 + f) == Nothing
                            && walk (f + stepF) (r + stepR)
                in if abs df <= 1 && abs dr <= 1
                    then True
                    else walk
                        (fileOf source + stepF)
                        (rankOf source + stepR)
        in case kind of
            Pawn ->
                let direction = if attacker == White then 1 else -1
                in abs df == 1 && dr == direction
            Knight -> (abs df == 1 && abs dr == 2)
                    || (abs df == 2 && abs dr == 1)
            Bishop -> sameDiagonal && df /= 0 && clearPath
            Rook -> sameLine && (df /= 0 || dr /= 0) && clearPath
            Queen -> (sameDiagonal || sameLine)
                  && (df /= 0 || dr /= 0) && clearPath
            King -> max (abs df) (abs dr) == 1

isInCheck :: Board -> Color -> Bool
isInCheck board color =
    case kingSquare board color of
        Nothing -> True
        Just square ->
            isSquareAttacked board square
                (if color == White then Black else White)
