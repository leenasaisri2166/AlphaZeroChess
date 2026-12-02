module Chess.Move
    ( MoveFlag(..)
    , Move(..)
    , MoveList
    , isPromotion
    , isCapture
    ) where

import Chess.Types
import Data.Array ((!))

data MoveFlag
    = NormalMove
    | KingSideCastle
    | QueenSideCastle
    | EnPassant
    | Promotion
    | PromotionCapture
    deriving (Eq, Show)

data Move = Move
    { fromSquare :: Square
    , toSquare :: Square
    , promotion :: Maybe PieceType
    , moveFlag :: MoveFlag
    }
    deriving (Eq, Show)

type MoveList = [Move]

isPromotion :: Move -> Bool
isPromotion move = promotion move /= Nothing

isCapture :: Move -> Board -> Bool
isCapture move board =
    case moveFlag move of
        EnPassant -> True
        PromotionCapture -> True
        _ -> board ! toSquare move /= Nothing
