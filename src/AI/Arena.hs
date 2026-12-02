module AI.Arena
    ( ArenaConfig(..)
    , ArenaGame(..)
    , ArenaStats(..)
    , defaultArenaConfig
    , playArenaGame
    , summarizeArena
    , candidateScore
    , relativeElo
    ) where

import Chess.Types
import Chess.Move
import Chess.Rules
import AI.NeuralPUCT
import AI.SelfPlay (repetitionKey)

import Control.Monad (unless)
import qualified Data.Map.Strict as Map

data ArenaConfig = ArenaConfig
    { arenaSearchConfig :: NeuralSearchConfig
    , arenaMaximumPlies :: Int
    } deriving (Show)

defaultArenaConfig :: ArenaConfig
defaultArenaConfig =
    ArenaConfig
        { arenaSearchConfig =
            defaultSearchConfig
                { simulationCount = 25
                , explorationFactor = 1.5
                }
        , arenaMaximumPlies = 500
        }

data ArenaGame = ArenaGame
    { candidateColor :: Color
    , arenaWinner :: Maybe Color
    , arenaTermination :: String
    , arenaTruncated :: Bool
    , arenaMoves :: [Move]
    , arenaFinalState :: GameState
    } deriving (Show)

data ArenaStats = ArenaStats
    { candidateWins :: Int
    , candidateLosses :: Int
    , candidateDraws :: Int
    , truncatedGames :: Int
    } deriving (Show, Eq)

playArenaGame
    :: NeuralEvaluator
    -> NeuralEvaluator
    -> ArenaConfig
    -> Color
    -> GameState
    -> IO ArenaGame
playArenaGame incumbent candidate config color start = do
    unless (arenaMaximumPlies config > 0) $
        ioError (userError "Invalid maximum plies")
    let history = Map.singleton (repetitionKey start) 1
    gameLoop 0 start history []
  where
    finish winner reason truncated state moves =
        return ArenaGame
            { candidateColor = color
            , arenaWinner = winner
            , arenaTermination = reason
            , arenaTruncated = truncated
            , arenaMoves = reverse moves
            , arenaFinalState = state
            }

    gameLoop ply state history moves =
        case gameResult state of
            Checkmate winner ->
                finish (Just winner) "Checkmate" False state moves
            Stalemate ->
                finish Nothing "Stalemate" False state moves
            DrawInsufficientMaterial ->
                finish Nothing "Insufficient material" False state moves
            DrawFiftyMoveRule ->
                finish Nothing "Fifty-move rule" False state moves
            Ongoing
                | repetitions >= 3 ->
                    finish Nothing "Threefold repetition" False state moves
                | ply >= arenaMaximumPlies config ->
                    finish Nothing "Maximum plies" True state moves
                | otherwise -> do
                    let evaluator =
                            if activeColor state == color
                                then candidate
                                else incumbent
                    result <-
                        neuralSearchWith evaluator (arenaSearchConfig config) state
                    move <-
                        case neuralBestMove result of
                            Just selected -> return selected
                            Nothing ->
                                ioError (userError "Search returned no move")
                    unless (move `elem` legalMoves state) $
                        ioError (userError "Arena selected illegal move")
                    let nextState = applyMove state move
                        nextHistory =
                            Map.insertWith
                                (+)
                                (repetitionKey nextState)
                                1
                                history
                    gameLoop (ply + 1) nextState nextHistory (move : moves)
              where
                repetitions = Map.findWithDefault 0 (repetitionKey state) history

summarizeArena :: [ArenaGame] -> ArenaStats
summarizeArena games =
    ArenaStats
        { candidateWins = length wins
        , candidateLosses = length losses
        , candidateDraws = length draws
        , truncatedGames = length truncated
        }
  where
    completed = filter (not . arenaTruncated) games
    wins =
        [ game
        | game <- completed
        , arenaWinner game == Just (candidateColor game)
        ]
    losses =
        [ game
        | game <- completed
        , Just winner <- [arenaWinner game]
        , winner /= candidateColor game
        ]
    draws =
        [ game
        | game <- completed
        , arenaWinner game == Nothing
        ]
    truncated = filter arenaTruncated games

candidateScore :: ArenaStats -> Maybe Double
candidateScore stats
    | total == 0 = Nothing
    | otherwise =
        Just
            ( (fromIntegral (candidateWins stats)
                + 0.5 * fromIntegral (candidateDraws stats))
                / fromIntegral total
            )
  where
    total =
        candidateWins stats
            + candidateLosses stats
            + candidateDraws stats

relativeElo :: ArenaStats -> Maybe Double
relativeElo stats = do
    score <- candidateScore stats
    if score <= 0 || score >= 1
        then Nothing
        else Just (400 * logBase 10 (score / (1 - score)))
