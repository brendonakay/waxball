{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}

-- This module contains Season logic for a league season of scheduled rounds.
-- Follows the same patterns as WaxBall.Game with StateT monad usage.

module WaxBall.Season
  ( SeasonState (..),
    GameResult (..),
    LeagueTeam (..),
    TeamStats (..),
    WinningTeam (..),
    Season,
    emptySeason,
    newSeasonState,
    hasStarted,
    isSeasonComplete,
    currentMatchups,
    playRound,
    sideOf,
    teamWon,
    teamStats,
    standings,
    teamGames,
    winnerFor,
    runPlayRound,
  )
where

import Control.Monad.State
import Data.Aeson (FromJSON, ToJSON)
import Data.IORef
import Data.List (find, sortOn)
import Data.Maybe (fromMaybe)
import Data.Ord (Down (..))
import GHC.Generics (Generic)
import WaxBall.Game (GameState (..), Player, initialGameState, newGameState)
import WaxBall.League (Matchup (..), TeamId, schedule)
import WaxBall.State (playGameToCompletion)

-- State Transformer for Season logic (following WaxBall.Game pattern)
type Season = StateT SeasonState IO

-- Union type for winning team, also used for the side a team played on
data WinningTeam = HomeTeam | AwayTeam
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

-- An account's saved team, loaded fresh before each round
data LeagueTeam = LeagueTeam
  { teamId :: TeamId,
    teamName :: String,
    lineup :: [Player],
    startingPitcher :: Player
  }
  deriving (Show, Eq, Generic)

-- Result of a completed game
data GameResult = GameResult
  { gameNumber :: Int,
    roundNumber :: Int,
    homeTeamId :: TeamId,
    awayTeamId :: TeamId,
    homeTeamScore :: Int,
    awayTeamScore :: Int,
    winningTeam :: WinningTeam,
    totalInnings :: Int,
    gameState :: Maybe GameState -- Nothing when loaded from storage; see User.SeasonStore.loadGameState
  }
  deriving (Show, Eq, Generic)

-- Team statistics for the season
data TeamStats = TeamStats
  { wins :: Int,
    losses :: Int,
    totalRuns :: Int,
    totalRunsAllowed :: Int
  }
  deriving (Show, Eq, Generic, ToJSON, FromJSON)

data SeasonState = SeasonState
  { currentRound :: Int, -- 1-based; past the schedule once complete
    leagueTeams :: [(TeamId, String)],
    rounds :: [[Matchup]],
    gameResults :: [GameResult] -- Newest first
  }
  deriving (Show, Eq, Generic)

emptySeason :: SeasonState
emptySeason = newSeasonState []

newSeasonState :: [(TeamId, String)] -> SeasonState
newSeasonState teams =
  SeasonState
    { currentRound = 1,
      leagueTeams = teams,
      rounds = schedule (map fst teams),
      gameResults = []
    }

hasStarted :: SeasonState -> Bool
hasStarted = not . null . rounds

isSeasonComplete :: SeasonState -> Bool
isSeasonComplete s = hasStarted s && currentRound s > length (rounds s)

currentMatchups :: SeasonState -> [Matchup]
currentMatchups s = concat (take 1 (drop (currentRound s - 1) (rounds s)))

-- Play every game in the current round with each team's saved lineup.
playRound :: [LeagueTeam] -> Season (Either String ())
playRound teams = do
  seasonState <- get
  case roundGames teams seasonState of
    Left msg -> return (Left msg)
    Right games -> do
      mapM_ playMatch games
      modify (\s -> s {currentRound = currentRound s + 1})
      return (Right ())

roundGames :: [LeagueTeam] -> SeasonState -> Either String [(LeagueTeam, LeagueTeam)]
roundGames teams s
  | not (hasStarted s) = Left "Start a season first."
  | isSeasonComplete s = Left "The season is over."
  | otherwise = mapM (matchTeams s teams) (currentMatchups s)

matchTeams :: SeasonState -> [LeagueTeam] -> Matchup -> Either String (LeagueTeam, LeagueTeam)
matchTeams s teams (Matchup home away) = (,) <$> findTeam home <*> findTeam away
  where
    findTeam tid = maybe (Left (missing tid)) Right (find ((== tid) . teamId) teams)
    missing tid = fromMaybe "A league team" (lookup tid (leagueTeams s)) ++ " needs a saved team before this round."

playMatch :: (LeagueTeam, LeagueTeam) -> Season ()
playMatch (home, away) = do
  (_, initial) <- liftIO $ runStateT (initialGameState (lineup home) (lineup away) (startingPitcher home) (startingPitcher away)) newGameState
  gameRef <- liftIO $ newIORef initial
  final <- liftIO $ playGameToCompletion gameRef
  modify (recordGame (teamId home) (teamId away) final)

recordGame :: TeamId -> TeamId -> GameState -> SeasonState -> SeasonState
recordGame home away final s = s {gameResults = result : gameResults s}
  where
    result =
      GameResult
        { gameNumber = length (gameResults s) + 1,
          roundNumber = currentRound s,
          homeTeamId = home,
          awayTeamId = away,
          homeTeamScore = homeScore final,
          awayTeamScore = awayScore final,
          winningTeam = winnerFor (homeScore final) (awayScore final),
          totalInnings = inning final,
          gameState = Just final
        }

winnerFor :: Int -> Int -> WinningTeam
winnerFor home away = if home > away then HomeTeam else AwayTeam

sideOf :: TeamId -> GameResult -> Maybe WinningTeam
sideOf tid result
  | homeTeamId result == tid = Just HomeTeam
  | awayTeamId result == tid = Just AwayTeam
  | otherwise = Nothing

teamWon :: TeamId -> GameResult -> Bool
teamWon tid result = sideOf tid result == Just (winningTeam result)

teamGames :: TeamId -> [GameResult] -> [GameResult]
teamGames tid = filter ((/= Nothing) . sideOf tid)

teamStats :: TeamId -> [GameResult] -> TeamStats
teamStats tid results = foldr (addGame tid) (TeamStats 0 0 0 0) (teamGames tid results)

addGame :: TeamId -> GameResult -> TeamStats -> TeamStats
addGame tid result ts =
  ts
    { wins = wins ts + fromEnum won,
      losses = losses ts + fromEnum (not won),
      totalRuns = totalRuns ts + scored,
      totalRunsAllowed = totalRunsAllowed ts + allowed
    }
  where
    won = teamWon tid result
    (scored, allowed)
      | sideOf tid result == Just HomeTeam = (homeTeamScore result, awayTeamScore result)
      | otherwise = (awayTeamScore result, homeTeamScore result)

-- Most wins first, then best run differential.
standings :: SeasonState -> [((TeamId, String), TeamStats)]
standings s = sortOn rank [(team, teamStats (fst team) (gameResults s)) | team <- leagueTeams s]
  where
    rank (_, ts) = (Down (wins ts), Down (totalRuns ts - totalRunsAllowed ts))

-- Play the current round of a loaded season, returning the season after it.
runPlayRound :: [LeagueTeam] -> SeasonState -> IO (Either String SeasonState)
runPlayRound teams seasonState = do
  (result, played) <- runStateT (playRound teams) seasonState
  return (played <$ result)
