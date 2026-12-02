module Chess.Rules
    ( pseudoLegalMoves
    , legalMoves
    , applyMove
    , gameResult
    , GameResult(..)
    ) where

import Chess.Types
import Chess.Move
import Chess.Attack

import Data.Array ((!),(//))

data GameResult
    = Ongoing
    | Checkmate Color
    | Stalemate
    | DrawInsufficientMaterial
    | DrawFiftyMoveRule
    deriving (Eq, Show)

otherColor :: Color -> Color
otherColor White = Black
otherColor Black = White

fileOf :: Square -> Int
fileOf s = s `mod` 8

rankOf :: Square -> Int
rankOf s = s `div` 8

inside :: Int -> Int -> Bool
inside f r = f >= 0 && f < 8 && r >= 0 && r < 8

square :: Int -> Int -> Square
square f r = r * 8 + f

pieceAt :: GameState -> Square -> Maybe Piece
pieceAt state s = gameBoard state ! s

slidingMoves :: GameState -> Square -> [(Int, Int)] -> MoveList
slidingMoves state source directions =
    concatMap generate directions
  where
    board = gameBoard state
    movingColor = activeColor state

    generate (df, dr) =
        walk
            (fileOf source + df)
            (rankOf source + dr)
            (signum df)
            (signum dr)

    walk f r stepF stepR
        | not (inside f r) = []
        | otherwise =
            let destination = square f r
            in case board ! destination of
                Nothing ->
                    Move source destination Nothing NormalMove
                    : walk (f + stepF) (r + stepR) stepF stepR
                Just piece
                    | pieceColor piece /= movingColor
                    , pieceType piece /= King ->
                        [Move source destination Nothing NormalMove]
                    | otherwise -> []

knightMoves :: GameState -> Square -> MoveList
knightMoves state source =
    [ Move source destination Nothing NormalMove
    | (df, dr) <- offsets
    , let f = fileOf source + df
    , let r = rankOf source + dr
    , inside f r
    , let destination = square f r
    , case pieceAt state destination of
        Nothing -> True
        Just p -> pieceColor p /= activeColor state
               && pieceType p /= King
    ]
  where
    offsets =
        [(1,2),(2,1),(2,-1),(1,-2),
         (-1,-2),(-2,-1),(-2,1),(-1,2)]

kingMoves :: GameState -> Square -> MoveList
kingMoves state source =
    [ Move source destination Nothing NormalMove
    | df <- [-1..1]
    , dr <- [-1..1]
    , (df, dr) /= (0, 0)
    , let f = fileOf source + df
    , let r = rankOf source + dr
    , inside f r
    , let destination = square f r
    , case pieceAt state destination of
        Nothing -> True
        Just p -> pieceColor p /= activeColor state
               && pieceType p /= King
    ]

pawnMoves :: GameState -> Square -> MoveList
pawnMoves state source =
    forwardMoves ++ captureMoves
  where
    board = gameBoard state
    color = activeColor state
    direction = if color == White then 1 else -1
    startRank = if color == White then 1 else 6
    promotionRank = if color == White then 7 else 0
    f = fileOf source
    r = rankOf source

    promote destination flag =
        [Move source destination (Just kind) flag
        | kind <- [Queen,Rook,Bishop,Knight]]

    makeMove destination flag
        | rankOf destination == promotionRank =
            let promotionFlag =
                    if flag == EnPassant
                        then Promotion
                        else if board ! destination /= Nothing
                            then PromotionCapture
                            else Promotion
            in promote destination promotionFlag
        | otherwise =
            [Move source destination Nothing flag]

    forwardMoves =
        let nextRank = r + direction
        in if not (inside f nextRank)
           || board ! square f nextRank /= Nothing
            then []
            else
                let first = square f nextRank
                    one = makeMove first NormalMove
                    twoRank = r + 2 * direction
                    two =
                        if r == startRank
                           && board ! square f twoRank == Nothing
                            then [Move source (square f twoRank) Nothing NormalMove]
                            else []
                in one ++ two

    captureMoves =
        concat [capture df | df <- [-1,1]]

    capture df =
        let targetFile = f + df
            targetRank = r + direction
        in if not (inside targetFile targetRank)
            then []
            else
                let destination = square targetFile targetRank
                    targetPiece = board ! destination
                    normalCapture =
                        case targetPiece of
                            Just p
                                | pieceColor p /= color
                                , pieceType p /= King ->
                                    makeMove destination NormalMove
                            _ -> []
                    epCapture =
                        if enPassantSquare state == Just destination
                           && targetPiece == Nothing
                            then
                                let capturedSquare = destination - direction * 8
                                in case board ! capturedSquare of
                                    Just p
                                        | pieceType p == Pawn
                                        , pieceColor p /= color ->
                                            [Move source destination Nothing EnPassant]
                                    _ -> []
                            else []
                in normalCapture ++ epCapture

castleMoves :: GameState -> Square -> MoveList
castleMoves state source =
    if isInCheck board color
        then []
        else kingSide ++ queenSide
  where
    board = gameBoard state
    color = activeColor state
    rights = castlingRights state
    home = if color == White then 4 else 60
    rookPiece = Piece color Rook
    kingPiece = Piece color King
    enemy = otherColor color
    canCastleKing =
        if color == White then whiteKingSide rights else blackKingSide rights
    canCastleQueen =
        if color == White then whiteQueenSide rights else blackQueenSide rights
    kingSide =
        if source == home
           && board ! home == Just kingPiece
           && board ! (home + 3) == Just rookPiece
           && canCastleKing
           && all (\s -> board ! s == Nothing) [home+1,home+2]
           && all (\s -> not (isSquareAttacked board s enemy)) [home+1,home+2]
            then [Move home (home+2) Nothing KingSideCastle]
            else []
    queenSide =
        if source == home
           && board ! home == Just kingPiece
           && board ! (home - 4) == Just rookPiece
           && canCastleQueen
           && all (\s -> board ! s == Nothing) [home-1,home-2,home-3]
           && all (\s -> not (isSquareAttacked board s enemy)) [home-1,home-2]
            then [Move home (home-2) Nothing QueenSideCastle]
            else []

pseudoLegalMoves :: GameState -> MoveList
pseudoLegalMoves state =
    concatMap movesFor [0..63]
  where
    board = gameBoard state
    movesFor source =
        case board ! source of
            Nothing -> []
            Just piece
                | pieceColor piece /= activeColor state -> []
                | otherwise ->
                    case pieceType piece of
                        Pawn -> pawnMoves state source
                        Knight -> knightMoves state source
                        Bishop -> slidingMoves state source [(1,1),(1,-1),(-1,1),(-1,-1)]
                        Rook -> slidingMoves state source [(1,0),(-1,0),(0,1),(0,-1)]
                        Queen -> slidingMoves state source
                            [(1,1),(1,-1),(-1,1),(-1,-1),(1,0),(-1,0),(0,1),(0,-1)]
                        King -> kingMoves state source ++ castleMoves state source

removeRights :: CastlingRights -> Square -> Maybe Piece -> CastlingRights
removeRights rights _ Nothing = rights
removeRights rights square (Just piece) =
    case (pieceColor piece, pieceType piece, square) of
        (White, King, _) ->
            rights { whiteKingSide = False, whiteQueenSide = False }
        (Black, King, _) ->
            rights { blackKingSide = False, blackQueenSide = False }
        (White, Rook, 7) ->
            rights { whiteKingSide = False }
        (White, Rook, 0) ->
            rights { whiteQueenSide = False }
        (Black, Rook, 63) ->
            rights { blackKingSide = False }
        (Black, Rook, 56) ->
            rights { blackQueenSide = False }
        _ -> rights

applyMove :: GameState -> Move -> GameState
applyMove state move =
    let board = gameBoard state
        from = fromSquare move
        to = toSquare move
        Just movingPiece = board ! from
        capturedSquare =
            if moveFlag move == EnPassant
                then to - (if activeColor state == White then 8 else -8)
                else to
        capturedPiece = board ! capturedSquare
        movedPiece =
            case promotion move of
                Nothing -> movingPiece
                Just kind -> Piece (activeColor state) kind
        baseUpdates = [(from, Nothing), (to, Just movedPiece)]
        updates =
            case moveFlag move of
                EnPassant -> baseUpdates ++ [(capturedSquare, Nothing)]
                KingSideCastle ->
                    let rookFrom = if activeColor state == White then 7 else 63
                        rookTo = rookFrom - 2
                    in baseUpdates ++ [(rookFrom,Nothing),(rookTo,Just (Piece (activeColor state) Rook))]
                QueenSideCastle ->
                    let rookFrom = if activeColor state == White then 0 else 56
                        rookTo = rookFrom + 3
                    in baseUpdates ++ [(rookFrom,Nothing),(rookTo,Just (Piece (activeColor state) Rook))]
                _ -> baseUpdates
        newBoard = board // updates
        newRights =
            removeRights
                (removeRights (castlingRights state) from (Just movingPiece))
                capturedSquare capturedPiece
        isPawn = pieceType movingPiece == Pawn
        isCapture = capturedPiece /= Nothing || moveFlag move == EnPassant
        nextEP =
            if isPawn && abs (to - from) == 16
                then Just ((from + to) `div` 2)
                else Nothing
        nextHalf =
            if isPawn || isCapture then 0 else halfMoveClock state + 1
        nextFull =
            fullMoveNumber state
            + if activeColor state == Black then 1 else 0
    in GameState
        { gameBoard = newBoard
        , activeColor = otherColor (activeColor state)
        , castlingRights = newRights
        , enPassantSquare = nextEP
        , halfMoveClock = nextHalf
        , fullMoveNumber = nextFull
        }

legalMoves :: GameState -> MoveList
legalMoves state =
    filter safe (pseudoLegalMoves state)
  where
    movingColor = activeColor state
    safe move =
        not (isInCheck
            (gameBoard (applyMove state move))
            movingColor)

insufficientMaterial :: Board -> Bool
insufficientMaterial board =
    let pieces =
            [ p | s <- [0..63], Just p <- [board ! s], pieceType p /= King ]
        kingsOnly = null pieces
        oneMinor =
            case pieces of
                [piece] -> pieceType piece `elem` [Bishop,Knight]
                _ -> False
        bishopsOnly =
            length pieces == 2
            && all (\p -> pieceType p == Bishop) pieces
            && (bishopColor (pieces !! 0) == bishopColor (pieces !! 1))
    in kingsOnly || oneMinor || bishopsOnly
  where
    bishopColor p =
        let Just squareIndex =
                case [ s | s <- [0..63], board ! s == Just p ] of
                    (s:_) -> Just s
                    [] -> Nothing
        in (squareIndex `mod` 8 + squareIndex `div` 8) `mod` 2

gameResult :: GameState -> GameResult
gameResult state
    | null moves && isInCheck (gameBoard state) (activeColor state) =
        Checkmate (otherColor (activeColor state))
    | null moves = Stalemate
    | insufficientMaterial (gameBoard state) = DrawInsufficientMaterial
    | halfMoveClock state >= 100 = DrawFiftyMoveRule
    | otherwise = Ongoing
  where
    moves = legalMoves state
