module Chess.Board
    ( initialState
    , parseFEN
    , toFEN
    , squareIndex
    , squareName
    , renderBoard
    ) where

import Chess.Types

import Data.Array (bounds, listArray, (!))
import Data.Char (ord)
import Data.List (intercalate, nub)
import Text.Read (readMaybe)

squareIndex :: String -> Maybe Square
squareIndex [file, rank]
    | file >= 'a' && file <= 'h'
    , rank >= '1' && rank <= '8' =
        Just ((ord rank - ord '1') * 8 + (ord file - ord 'a'))
squareIndex _ = Nothing

squareName :: Square -> String
squareName i
    | i >= 0 && i < 64 =
        [toEnum (ord 'a' + i `mod` 8),
         toEnum (ord '1' + i `div` 8)]
    | otherwise = error "Invalid square index"

pieceFromChar :: Char -> Maybe Piece
pieceFromChar c =
    case c of
        'K' -> Just (Piece White King)
        'Q' -> Just (Piece White Queen)
        'R' -> Just (Piece White Rook)
        'B' -> Just (Piece White Bishop)
        'N' -> Just (Piece White Knight)
        'P' -> Just (Piece White Pawn)
        'k' -> Just (Piece Black King)
        'q' -> Just (Piece Black Queen)
        'r' -> Just (Piece Black Rook)
        'b' -> Just (Piece Black Bishop)
        'n' -> Just (Piece Black Knight)
        'p' -> Just (Piece Black Pawn)
        _ -> Nothing

isPieceChar :: Char -> Bool
isPieceChar c = c `elem` "KQRBNPkqrbnp"

pieceToChar :: Piece -> Char
pieceToChar (Piece color kind) =
    let c = case kind of
            King -> 'k'
            Queen -> 'q'
            Rook -> 'r'
            Bishop -> 'b'
            Knight -> 'n'
            Pawn -> 'p'
    in case color of
        White -> toEnum (ord c - 32)
        Black -> c

parseRank :: Int -> String -> Either String [(Square, Maybe Piece)]
parseRank rank row = go 0 row
  where
    go file []
        | file == 8 = Right []
        | otherwise = Left "FEN rank must contain 8 squares."

    go file (c:cs)
        | c >= '1' && c <= '8' =
            let count = read [c] :: Int
            in if file + count > 8
                then Left "Invalid FEN rank width."
                else do
                    rest <- go (file + count) cs
                    let emptySquares =
                            [ (rank * 8 + f, Nothing)
                            | f <- [file .. file + count - 1]
                            ]
                    return (emptySquares ++ rest)

        | isPieceChar c =
            if file >= 8
                then Left "Too many squares in rank."
                else do
                    rest <- go (file + 1) cs
                    return ((rank * 8 + file, pieceFromChar c) : rest)

        | otherwise =
            Left ("Invalid FEN character: " ++ [c])

splitRanks :: String -> [String]
splitRanks s =
    case break (== '/') s of
        (rank, []) -> [rank]
        (rank, _ : rest) -> rank : splitRanks rest

parsePlacement :: String -> Either String Board
parsePlacement placement = do
    let ranks = splitRanks placement
    if length ranks /= 8
        then Left "FEN must contain exactly 8 ranks."
        else do
            parsed <- sequence
                [ parseRank (7 - r) row
                | (r, row) <- zip [0..] ranks
                ]
            let squares =
                    concat parsed
            if length squares /= 64
                then Left "Invalid board size."
                else
                    let pieceAt i =
                            case lookup i squares of
                                Just piece -> piece
                                Nothing -> Nothing
                        ordered = [pieceAt i | i <- [0..63]]
                    in if bounds (listArray (0, 63) ordered) /= (0, 63)
                        then Left "Invalid board size."
                        else Right (listArray (0, 63) ordered)

parseActive :: String -> Either String Color
parseActive "w" = Right White
parseActive "b" = Right Black
parseActive _ = Left "Invalid active color."

parseCastling :: String -> Either String CastlingRights
parseCastling "-" =
    Right (CastlingRights False False False False)
parseCastling s
    | null s = Left "Invalid castling rights."
    | any (`notElem` "KQkq") s =
        Left "Invalid castling character."
    | length (nub s) /= length s =
        Left "Duplicate castling permission."
    | otherwise =
        Right (CastlingRights
            ('K' `elem` s)
            ('Q' `elem` s)
            ('k' `elem` s)
            ('q' `elem` s))

parseEnPassant :: Color -> String -> Either String (Maybe Square)
parseEnPassant _ "-" = Right Nothing
parseEnPassant color s =
    case squareIndex s of
        Nothing -> Left "Invalid en passant square."
        Just i ->
            let expectedRank = if color == White then '6' else '3'
            in if last s == expectedRank
                then Right (Just i)
                else Left "Invalid en passant rank."

parseCounter :: String -> Either String Int
parseCounter s =
    case readMaybe s of
        Just n | n >= 0 -> Right n
        _ -> Left "Invalid move counter."

parseFEN :: String -> Either String GameState
parseFEN fen =
    case words fen of
        [placement, active, castling, ep, half, full] -> do
            board <- parsePlacement placement
            color <- parseActive active
            rights <- parseCastling castling
            enPassant <- parseEnPassant color ep
            halfClock <- parseCounter half
            fullNumber <- parseCounter full
            if fullNumber < 1
                then Left "Full move number must be positive."
                else
                    let pieces =
                            [ p
                            | Just p <- map (board !) [0..63]
                            ]
                        whiteKings =
                            length
                            [ p | p <- pieces
                            , pieceColor p == White
                            , pieceType p == King
                            ]
                        blackKings =
                            length
                            [ p | p <- pieces
                            , pieceColor p == Black
                            , pieceType p == King
                            ]
                    in if whiteKings /= 1 || blackKings /= 1
                        then Left "Position must contain one king per side."
                        else Right GameState
                            { gameBoard = board
                            , activeColor = color
                            , castlingRights = rights
                            , enPassantSquare = enPassant
                            , halfMoveClock = halfClock
                            , fullMoveNumber = fullNumber
                            }
        _ -> Left "FEN must contain exactly 6 fields."

initialFEN :: String
initialFEN =
    "rnbqkbnr/pppppppp/8/8/8/8/PPPPPPPP/RNBQKBNR w KQkq - 0 1"

initialState :: GameState
initialState =
    case parseFEN initialFEN of
        Right state -> state
        Left err -> error err

encodeRank :: Board -> Int -> String
encodeRank board rank =
    go [board ! (rank * 8 + file) | file <- [0..7]] 0
  where
    go [] count
        | count == 0 = ""
        | otherwise = show count
    go (Nothing:xs) count =
        go xs (count + 1)
    go (Just p:xs) count =
        (if count == 0 then "" else show count)
        ++ [pieceToChar p]
        ++ go xs 0

toFEN :: GameState -> String
toFEN state =
    let board = gameBoard state
        placement =
            intercalate "/"
                [ encodeRank board rank
                | rank <- [7,6..0]
                ]
        active =
            case activeColor state of
                White -> "w"
                Black -> "b"
        rights = castlingRights state
        castling =
            let s =
                    concat
                    [ if whiteKingSide rights then "K" else ""
                    , if whiteQueenSide rights then "Q" else ""
                    , if blackKingSide rights then "k" else ""
                    , if blackQueenSide rights then "q" else ""
                    ]
            in if null s then "-" else s
        ep = maybe "-" squareName (enPassantSquare state)
    in unwords
        [ placement
        , active
        , castling
        , ep
        , show (halfMoveClock state)
        , show (fullMoveNumber state)
        ]

renderBoard :: GameState -> String
renderBoard state =
    unlines $
        [ "    a b c d e f g h"
        , "  +-----------------+"
        ]
        ++
        [ show (rank + 1) ++ " | "
          ++ intercalate " "
              [ display (gameBoard state ! (rank * 8 + file))
              | file <- [0..7]
              ]
          ++ " |"
        | rank <- [7,6..0]
        ]
        ++
        [ "  +-----------------+"
        , "    a b c d e f g h"
        ]
  where
    display Nothing = "."
    display (Just p) = [pieceToChar p]
