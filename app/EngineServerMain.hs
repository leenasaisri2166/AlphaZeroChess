{-# LANGUAGE OverloadedStrings #-}

module Main where

import Chess.Types
import Chess.Board
import Chess.Move
import Chess.Rules
import AI.NeuralBridge
import AI.NeuralPUCT

import Control.Exception (IOException, try)
import Control.Monad (unless)
import Data.Aeson
import Data.Aeson.Types (Pair)
import Data.Char (toLower)
import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Lazy.Char8 as BL
import System.Environment (getArgs)
import System.IO

data EngineRequest = EngineRequest
    { requestCommand :: String
    , requestFEN :: Maybe String
    , requestMove :: Maybe String
    , requestSimulations :: Maybe Int
    } deriving (Show)

instance FromJSON EngineRequest where
    parseJSON = withObject "EngineRequest" $ \objectValue ->
        EngineRequest
            <$> objectValue .: "command"
            <*> objectValue .:? "fen"
            <*> objectValue .:? "move"
            <*> objectValue .:? "simulations"

promotionText :: PieceType -> String
promotionText Queen = "q"
promotionText Rook = "r"
promotionText Bishop = "b"
promotionText Knight = "n"
promotionText _ = ""

uciMove :: Move -> String
uciMove move =
    squareName (fromSquare move)
        ++ squareName (toSquare move)
        ++ maybe "" promotionText (promotion move)

success :: [Pair] -> Value
success fields = object (("success" .= True) : fields)

failure :: String -> Value
failure message =
    object
        [ "success" .= False
        , "error" .= message
        ]

statusText :: GameState -> String
statusText state =
    case gameResult state of
        Ongoing -> "ongoing"
        Checkmate White -> "white_wins"
        Checkmate Black -> "black_wins"
        Stalemate -> "stalemate"
        DrawInsufficientMaterial -> "insufficient_material"
        DrawFiftyMoveRule -> "fifty_move_rule"

stateFields :: GameState -> [Pair]
stateFields state =
    [ "fen" .= toFEN state
    , "turn" .= map toLower (show (activeColor state))
    , "status" .= statusText state
    , "legal_moves" .= map uciMove (legalMoves state)
    ]

getPosition :: EngineRequest -> Either String GameState
getPosition request =
    case requestFEN request of
        Nothing -> Left "FEN is required"
        Just fen -> parseFEN fen

handleRequest :: NeuralEvaluator -> EngineRequest -> IO Value
handleRequest evaluator request =
    case requestCommand request of
        "health" ->
            return (success ["engine" .= ("Haskell Neural PUCT" :: String)])
        "new_game" -> return (success (stateFields initialState))
        "legal_moves" -> withPosition
        "status" -> withPosition
        "apply_move" -> withPosition
        "ai_move" -> withPosition
        _ -> return (failure "Unknown command")
  where
    withPosition =
        case getPosition request of
            Left err -> return (failure err)
            Right state -> handlePosition evaluator request state

handlePosition :: NeuralEvaluator -> EngineRequest -> GameState -> IO Value
handlePosition evaluator request state =
    case requestCommand request of
        "legal_moves" -> return (success (stateFields state))
        "status" -> return (success (stateFields state))
        "apply_move" ->
            case gameResult state of
                Ongoing ->
                    case requestMove request of
                        Nothing -> return (failure "Move is required")
                        Just text ->
                            case filter ((== text) . uciMove) (legalMoves state) of
                                [move] ->
                                    let nextState = applyMove state move
                                    in return $
                                        success
                                            (("move" .= uciMove move) : stateFields nextState)
                                _ -> return (failure "Illegal move")
                _ -> return (failure "Game has ended")
        "ai_move" ->
            case gameResult state of
                Ongoing -> do
                    let simulations = maybe 25 id (requestSimulations request)
                    if simulations < 1 || simulations > 500
                        then return (failure "Simulations must be 1-500")
                        else do
                            let config =
                                    defaultSearchConfig
                                        { simulationCount = simulations
                                        , explorationFactor = 1.5
                                        }
                            result <- neuralSearchWith evaluator config state
                            case neuralBestMove result of
                                Nothing -> return (failure "No AI move found")
                                Just move
                                    | move `notElem` legalMoves state ->
                                        return (failure "Illegal AI move")
                                    | otherwise ->
                                        let nextState = applyMove state move
                                            fields =
                                                [ "move" .= uciMove move
                                                , "simulations" .= simulations
                                                ] ++ stateFields nextState
                                        in return (success fields)
                _ -> return (failure "Game has ended")
        _ -> return (failure "Unknown command")

serverLoop :: NeuralEvaluator -> IO ()
serverLoop evaluator = do
    eof <- isEOF
    unless eof $ do
        line <- BS.hGetLine stdin
        response <-
            case eitherDecodeStrict' line of
                Left err -> return (failure err)
                Right request -> do
                    result <- try (handleRequest evaluator request)
                        :: IO (Either IOException Value)
                    case result of
                        Left err -> return (failure (show err))
                        Right value -> return value
        BL.putStrLn (encode response)
        hFlush stdout
        serverLoop evaluator

main :: IO ()
main = do
    hSetBuffering stdin LineBuffering
    hSetBuffering stdout LineBuffering
    hSetEncoding stdin utf8
    hSetEncoding stdout utf8
    args <- getArgs
    let checkpoint =
            case args of
                path:_ -> path
                [] -> "neural_network/checkpoints/initial_model.pt"
        python = "neural_network/venv/Scripts/python.exe"
        script = "neural_network/inference_server.py"
    hPutStrLn stderr "Starting AlphaZero engine server"
    withNeuralEngine python script checkpoint $ \engine ->
        serverLoop (predictPosition engine)
