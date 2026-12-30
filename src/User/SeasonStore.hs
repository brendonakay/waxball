{-# LANGUAGE OverloadedStrings #-}

-- League seasons in SQLite: the newest season row is the current season.
module User.SeasonStore
  ( loadCurrentSeason,
    currentSeasonId,
    loadSeasonById,
    pastSeasons,
    loadGameState,
    startSeason,
    saveRound,
  )
where

import Data.Aeson (decode, encode)
import qualified Data.ByteString.Lazy as BL
import Data.Function (on)
import Data.List (groupBy)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text.Encoding as TE
import Database.SQLite.Simple
import WaxBall.Game (GameState)
import WaxBall.League (Matchup (..), TeamId)
import WaxBall.Season

-- The current season with its id, or Nothing before the first season starts.
loadCurrentSeason :: Connection -> IO (Maybe (Int, SeasonState))
loadCurrentSeason conn = do
  latest <- query_ conn "SELECT id, current_round FROM seasons ORDER BY id DESC LIMIT 1"
  case latest of
    [] -> return Nothing
    (seasonId, roundNum) : _ -> Just . (,) seasonId <$> loadSeason conn seasonId roundNum

currentSeasonId :: Connection -> IO (Maybe Int)
currentSeasonId conn = listToMaybe . map fromOnly <$> query_ conn "SELECT id FROM seasons ORDER BY id DESC LIMIT 1"

loadSeasonById :: Connection -> Int -> IO (Maybe SeasonState)
loadSeasonById conn seasonId = do
  found <- query conn "SELECT current_round FROM seasons WHERE id = ?" (Only seasonId)
  case found of
    [] -> return Nothing
    Only roundNum : _ -> Just <$> loadSeason conn seasonId roundNum

-- Every season but the current one, newest first, with its start time.
pastSeasons :: Connection -> IO [(Int, Text, SeasonState)]
pastSeasons conn = do
  rows <- query_ conn "SELECT id, current_round, created_at FROM seasons WHERE id < (SELECT MAX(id) FROM seasons) ORDER BY id DESC"
  mapM (\(seasonId, roundNum, createdAt) -> (,,) seasonId createdAt <$> loadSeason conn seasonId roundNum) rows

-- Nothing when the game is missing or its replay no longer decodes.
loadGameState :: Connection -> Int -> Int -> IO (Maybe GameState)
loadGameState conn seasonId number = do
  rows <- query conn "SELECT game_state FROM season_games WHERE season_id = ? AND game_number = ?" (seasonId, number)
  return (listToMaybe rows >>= decode . BL.fromStrict . TE.encodeUtf8 . fromOnly)

loadSeason :: Connection -> Int -> Int -> IO SeasonState
loadSeason conn seasonId roundNum = do
  teams <- query conn "SELECT team_id, team_name FROM season_teams WHERE season_id = ? ORDER BY rowid" (Only seasonId)
  matchups <- query conn "SELECT round, home_id, away_id FROM season_matchups WHERE season_id = ? ORDER BY round, rowid" (Only seasonId)
  games <- query conn "SELECT game_number, round, home_id, away_id, home_score, away_score, innings FROM season_games WHERE season_id = ? ORDER BY game_number DESC" (Only seasonId)
  return
    SeasonState
      { currentRound = roundNum,
        leagueTeams = teams,
        rounds = groupRounds matchups,
        gameResults = map gameFromRow games
      }

groupRounds :: [(Int, TeamId, TeamId)] -> [[Matchup]]
groupRounds rows = [[Matchup home away | (_, home, away) <- roundRows] | roundRows <- groupBy ((==) `on` roundOf) rows]
  where
    roundOf (r, _, _) = r

gameFromRow :: (Int, Int, TeamId, TeamId, Int, Int, Int) -> GameResult
gameFromRow (number, roundNum, home, away, homeRuns, awayRuns, innings) =
  GameResult
    { gameNumber = number,
      roundNumber = roundNum,
      homeTeamId = home,
      awayTeamId = away,
      homeTeamScore = homeRuns,
      awayTeamScore = awayRuns,
      winningTeam = winnerFor homeRuns awayRuns,
      totalInnings = innings,
      gameState = Nothing
    }

startSeason :: Connection -> [(TeamId, String)] -> IO ()
startSeason conn teams =
  withTransaction conn $ do
    execute_ conn "INSERT INTO seasons DEFAULT VALUES"
    seasonId <- lastInsertRowId conn
    executeMany
      conn
      "INSERT INTO season_teams (season_id, team_id, team_name) VALUES (?, ?, ?)"
      [(seasonId, tid, name) | (tid, name) <- teams]
    executeMany
      conn
      "INSERT INTO season_matchups (season_id, round, home_id, away_id) VALUES (?, ?, ?, ?)"
      [ (seasonId, roundNum, matchHome m, matchAway m)
      | (roundNum, matchups) <- zip [1 :: Int ..] (rounds (newSeasonState teams)),
        m <- matchups
      ]

-- Store the games a round added. False when another request already played it.
saveRound :: Connection -> Int -> SeasonState -> SeasonState -> IO Bool
saveRound conn seasonId before after =
  withTransaction conn $ do
    execute
      conn
      "UPDATE seasons SET current_round = ? WHERE id = ? AND current_round = ?"
      (currentRound after, seasonId, currentRound before)
    claimed <- (== 1) <$> changes conn
    if not claimed
      then return False
      else do
        executeMany conn "INSERT INTO season_games VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)" (map (gameRow seasonId) newGames)
        return True
  where
    newGames = take (length (gameResults after) - length (gameResults before)) (gameResults after)

gameRow :: Int -> GameResult -> (Int, Int, Int, TeamId, TeamId, Int, Int, Int, Text)
gameRow seasonId g =
  ( seasonId,
    gameNumber g,
    roundNumber g,
    homeTeamId g,
    awayTeamId g,
    homeTeamScore g,
    awayTeamScore g,
    totalInnings g,
    TE.decodeUtf8 (BL.toStrict (encode (gameState g)))
  )
