{-# LANGUAGE OverloadedStrings #-}

-- Each account's saved team: 9 batters in batting order and a starting pitcher.
module User.Team
  ( validateLineup,
    saveTeam,
    loadTeam,
    fetchLeagueTeams,
  )
where

import Data.List (nub)
import Data.Maybe (catMaybes)
import Database.SQLite.Simple
import User.Auth (loadPlayersByIds)
import User.Collection (ownedPlayerIds)
import WaxBall.Season (LeagueTeam (..))

-- Check a lineup against the player ids the user owns cards for.
validateLineup :: [Int] -> [Int] -> Maybe Int -> Either String ([Int], Int)
validateLineup _ _ Nothing = Left "Pick a starting pitcher."
validateLineup owned batterIds (Just pitcherId)
  | length batterIds /= 9 = Left "Pick exactly 9 batters."
  | hasDuplicates batterIds = Left "Each batter can only appear once in the lineup."
  | not (all (`elem` owned) batterIds) = Left "Every batter must be in your collection."
  | pitcherId `notElem` owned = Left "The pitcher must be in your collection."
  | otherwise = Right (batterIds, pitcherId)

hasDuplicates :: [Int] -> Bool
hasDuplicates xs = length (nub xs) /= length xs

-- Slot 0 is the pitcher; slots 1 to 9 are the batting order.
saveTeam :: Connection -> Int -> [Int] -> Int -> IO ()
saveTeam conn userId batterIds pitcherId =
  withTransaction conn $ do
    execute conn "DELETE FROM teams WHERE user_id = ?" (Only userId)
    executeMany
      conn
      "INSERT INTO teams (user_id, slot, player_id) VALUES (?, ?, ?)"
      [(userId, slot, playerId) | (slot, playerId) <- zip [0 :: Int ..] (pitcherId : batterIds)]

loadTeam :: Connection -> Int -> IO (Maybe ([Int], Int))
loadTeam conn userId = do
  rows <- query conn "SELECT player_id FROM teams WHERE user_id = ? ORDER BY slot" (Only userId)
  return $ case map fromOnly rows of
    pitcherId : batterIds -> Just (batterIds, pitcherId)
    [] -> Nothing

-- Every account with a valid saved team.
fetchLeagueTeams :: Connection -> IO [LeagueTeam]
fetchLeagueTeams conn = do
  accounts <- query_ conn "SELECT id, username FROM users WHERE id IN (SELECT user_id FROM teams) ORDER BY id"
  catMaybes <$> mapM (leagueTeam conn) accounts

leagueTeam :: Connection -> (Int, String) -> IO (Maybe LeagueTeam)
leagueTeam conn (userId, username) = do
  saved <- loadTeam conn userId
  owned <- ownedPlayerIds conn userId
  case saved >>= checkOwned owned of
    Nothing -> return Nothing
    Just (batterIds, pitcherId) -> do
      batters <- loadPlayersByIds conn batterIds
      pitchers <- loadPlayersByIds conn [pitcherId]
      return $ case pitchers of
        [pitcher] | length batters == length batterIds -> Just (LeagueTeam userId username batters pitcher)
        _ -> Nothing

checkOwned :: [Int] -> ([Int], Int) -> Maybe ([Int], Int)
checkOwned owned (batterIds, pitcherId) =
  either (const Nothing) Just (validateLineup owned batterIds (Just pitcherId))
