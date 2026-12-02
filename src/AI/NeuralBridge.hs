{-# LANGUAGE OverloadedStrings #-}

module AI.NeuralBridge
    ( NeuralEngine
    , NeuralPrediction(..)
    , startNeuralEngine
    , stopNeuralEngine
    , withNeuralEngine
    , predictPosition
    , moveToUCI
    ) where

import Chess.Types
import Chess.Board
import Chess.Move
import Chess.Rules

import Control.Exception (bracket, onException)
import Control.Monad (unless, when)
import Data.Aeson
import qualified Data.ByteString.Lazy.Char8 as BL
import Data.List (sort)
import System.Exit (ExitCode(..))
import System.IO
import System.Process

data NeuralEngine = NeuralEngine
    { engineInput :: Handle
    , engineOutput :: Handle
    , engineProcess :: ProcessHandle
    }

data MovePrior = MovePrior
    { priorUCI :: String
    , priorValue :: Double
    } deriving (Show)

instance FromJSON MovePrior where
    parseJSON = withObject "MovePrior" $ \o ->
        MovePrior <$> o .: "uci" <*> o .: "prior"

data ServerResponse = ServerResponse
    { responseOK :: Bool
    , responseStatus :: Maybe String
    , responseDevice :: Maybe String
    , responseValue :: Maybe Double
    , responseMoves :: Maybe [MovePrior]
    , responseError :: Maybe String
    }

instance FromJSON ServerResponse where
    parseJSON = withObject "ServerResponse" $ \o ->
        ServerResponse
            <$> o .: "ok"
            <*> o .:? "status"
            <*> o .:? "device"
            <*> o .:? "value"
            <*> o .:? "moves"
            <*> o .:? "error"

data NeuralPrediction = NeuralPrediction
    { neuralPolicy :: [(Move, Double)]
    , neuralValue :: Double
    } deriving (Show)

startNeuralEngine :: FilePath -> FilePath -> FilePath -> IO NeuralEngine
startNeuralEngine python script checkpoint = do
    let processConfig =
            (proc python
                [ "-u"
                , script
                , "--checkpoint"
                , checkpoint
                , "--threads"
                , "2"
                ])
                { std_in = CreatePipe
                , std_out = CreatePipe
                , std_err = Inherit
                }

    (inputHandle, outputHandle, _, processHandle) <- createProcess processConfig
    case (inputHandle, outputHandle) of
        (Just input, Just output) -> do
            let engine = NeuralEngine input output processHandle
            flip onException (stopNeuralEngine engine) $ do
                hSetBuffering input LineBuffering
                hSetBuffering output LineBuffering
                response <- sendRequest engine (object ["command" .= ("ping" :: String)])
                unless (responseOK response
                        && responseStatus response == Just "ready"
                        && responseDevice response == Just "cpu") $
                    ioError (userError "Python inference server did not become ready on CPU")
                return engine
        _ -> do
            terminateProcess processHandle
            _ <- waitForProcess processHandle
            ioError (userError "Could not create Python server pipes")

stopNeuralEngine :: NeuralEngine -> IO ()
stopNeuralEngine engine = do
    hClose (engineInput engine)
    exitCode <- waitForProcess (engineProcess engine)
    hClose (engineOutput engine)
    unless (exitCode == ExitSuccess) $
        ioError (userError ("Python inference server exited with " ++ show exitCode))

withNeuralEngine
    :: FilePath
    -> FilePath
    -> FilePath
    -> (NeuralEngine -> IO a)
    -> IO a
withNeuralEngine python script checkpoint =
    bracket
        (startNeuralEngine python script checkpoint)
        stopNeuralEngine

sendRequest :: NeuralEngine -> Value -> IO ServerResponse
sendRequest engine request = do
    BL.hPutStrLn (engineInput engine) (encode request)
    hFlush (engineInput engine)
    line <- hGetLine (engineOutput engine)
    case eitherDecode (BL.pack line) of
        Left err ->
            ioError (userError ("Invalid JSON response: " ++ err))
        Right response -> return response

moveToUCI :: Move -> String
moveToUCI move =
    squareName (fromSquare move)
    ++ squareName (toSquare move)
    ++ promotionSuffix
  where
    promotionSuffix =
        case promotion move of
            Nothing -> ""
            Just Queen -> "q"
            Just Rook -> "r"
            Just Bishop -> "b"
            Just Knight -> "n"
            Just _ -> error "Invalid promotion type"

predictPosition :: NeuralEngine -> GameState -> IO NeuralPrediction
predictPosition engine state =
    case gameResult state of
        Checkmate winner ->
            return NeuralPrediction
                { neuralPolicy = []
                , neuralValue =
                    if winner == activeColor state then 1 else -1
                }
        Ongoing -> predictOngoing
        _ ->
            return NeuralPrediction
                { neuralPolicy = []
                , neuralValue = 0
                }
  where
    predictOngoing = do
        response <- sendRequest engine (object ["fen" .= toFEN state])
        unless (responseOK response) $
            ioError (userError
                (maybe "Unknown neural inference error" id (responseError response)))

        value <- case responseValue response of
            Just result -> return result
            Nothing -> ioError (userError "Missing neural value")

        priors <- case responseMoves response of
            Just result -> return result
            Nothing -> ioError (userError "Missing policy priors")

        when (isNaN value || isInfinite value || value < -1 || value > 1) $
            ioError (userError "Invalid neural value")

        let legal = legalMoves state
            legalNames = map moveToUCI legal
            returnedNames = map priorUCI priors

        unless (sort legalNames == sort returnedNames) $
            ioError (userError "Haskell and Python legal moves disagree")

        let supplied = [(priorUCI prior, priorValue prior) | prior <- priors]
            matched =
                [ (move, probability)
                | move <- legal
                , Just probability <- [lookup (moveToUCI move) supplied]
                ]
            validProbability probability =
                not (isNaN probability)
                && not (isInfinite probability)
                && probability >= 0
                && probability <= 1

        unless (all (validProbability . snd) matched) $
            ioError (userError "Invalid neural policy")

        let total = sum (map snd matched)
        when (total <= 0 || abs (total - 1) > 0.001) $
            ioError (userError "Policy probabilities do not sum to one")

        return NeuralPrediction
            { neuralPolicy = [(move, probability / total) | (move, probability) <- matched]
            , neuralValue = value
            }
