module Chess.Types where

import Data.Array (Array)

type Square = Int

data Color
    = White
    | Black
    deriving (Eq, Show)

data PieceType
    = King
    | Queen
    | Rook
    | Bishop
    | Knight
    | Pawn
    deriving (Eq, Show)

data Piece = Piece
    { pieceColor :: Color
    , pieceType :: PieceType
    }
    deriving (Eq, Show)

type Board = Array Square (Maybe Piece)

data CastlingRights = CastlingRights
    { whiteKingSide :: Bool
    , whiteQueenSide :: Bool
    , blackKingSide :: Bool
    , blackQueenSide :: Bool
    }
    deriving (Eq, Show)

data GameState = GameState
    { gameBoard :: Board
    , activeColor :: Color
    , castlingRights :: CastlingRights
    , enPassantSquare :: Maybe Square
    , halfMoveClock :: Int
    , fullMoveNumber :: Int
    }
    deriving (Eq, Show)
