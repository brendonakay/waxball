{-# LANGUAGE OverloadedStrings #-}

module User.Seed
  ( regenerateCards,
    rerollPool,
    assignRandomCollection,
  )
where

import Control.Monad.State (evalState)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Database.SQLite.Simple
import System.Random (newStdGen)
import WaxBall.Card (Class (..), PitchingStats (..), Special (..), Type (..))
import WaxBall.Generator.Card

-- Player id, name and team.
type RosterPlayer = (Int, Text, Text)

-- Replace every player and card with a freshly generated pool and a random
-- collection per user. Saved teams are cleared since their cards are gone.
regenerateCards :: Connection -> IO ()
regenerateCards conn =
  withTransaction conn $ do
    execute_ conn "DELETE FROM teams"
    execute_ conn "DELETE FROM cards"
    execute_ conn "DELETE FROM players"
    drawAndInsert conn Nothing []
    userIds <- query_ conn "SELECT id FROM users ORDER BY id" :: IO [Only Int]
    mapM_ (assignRandomCollection conn . fromOnly) userIds

-- Replace the unowned pool with freshly generated cards; collections are kept.
-- Skips players someone already owns so every pool card can still be claimed.
rerollPool :: Connection -> IO ()
rerollPool conn =
  withTransaction conn $ do
    execute_ conn "DELETE FROM cards WHERE user_id IS NULL"
    execute_ conn "DELETE FROM players WHERE id NOT IN (SELECT player_id FROM cards) AND id NOT IN (SELECT player_id FROM teams)"
    ownedIds <- query_ conn "SELECT DISTINCT player_id FROM cards" :: IO [Only Int]
    drawAndInsert conn Nothing (map fromOnly ownedIds)

-- Excludes pool players so every pool card can still be claimed.
assignRandomCollection :: Connection -> Int -> IO ()
assignRandomCollection conn userId = do
  poolIds <- query_ conn "SELECT DISTINCT player_id FROM cards WHERE user_id IS NULL" :: IO [Only Int]
  drawAndInsert conn (Just userId) (map fromOnly poolIds)

drawAndInsert :: Connection -> Maybe Int -> [Int] -> IO ()
drawAndInsert conn owner excluded = do
  batters <- rosterPlayers conn "SELECT id, name, team FROM players WHERE era IS NULL ORDER BY id"
  pitchers <- rosterPlayers conn "SELECT id, name, team FROM players WHERE era IS NOT NULL ORDER BY id"
  gen <- newStdGen
  setId <- classicSetId conn
  let available = filter (\(pid, _, _) -> pid `notElem` excluded)
      drafts = evalState (drawCollection (available batters) (available pitchers)) gen
  mapM_ (insertDraft conn owner setId) drafts

rosterPlayers :: Connection -> Query -> IO [RosterPlayer]
rosterPlayers = query_

classicSetId :: Connection -> IO (Maybe Int)
classicSetId conn = do
  rows <- query_ conn "SELECT id FROM sets WHERE name = '1960 Classic Series'" :: IO [Only Int]
  return (fromOnly <$> listToMaybe rows)

insertDraft :: Connection -> Maybe Int -> Maybe Int -> CardDraft RosterPlayer -> IO ()
insertDraft conn owner setId draft = do
  rosterPlayer <- resolvePlayer conn (draftPlayer draft)
  insertCard conn owner setId (draftType draft) rosterPlayer

resolvePlayer :: Connection -> CardPlayer RosterPlayer -> IO RosterPlayer
resolvePlayer _ (Existing p) = return p
resolvePlayer conn (Generated np) = insertPlayer conn np

insertPlayer :: Connection -> NewPlayer -> IO RosterPlayer
insertPlayer conn np = do
  execute
    conn
    "INSERT INTO players (name, number, team, batting_average, on_base_percentage, slugging_percentage, \
    \era, wins, losses, strikeouts, whip, innings_pitched) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
    ( (name, npNumber np, team, npBattingAverage np, npOnBasePercentage np, npSluggingPercentage np)
        :. (npEra np, psWins <$> ps, psLosses <$> ps, psStrikeouts <$> ps, psWhip <$> ps, psInningsPitched <$> ps)
    )
  playerId <- lastInsertRowId conn
  return (fromIntegral playerId, name, team)
  where
    name = T.pack (npName np)
    team = T.pack (npTeam np)
    ps = npPitching np

-- Numbered after the highest card already in its set.
insertCard :: Connection -> Maybe Int -> Maybe Int -> Type -> RosterPlayer -> IO ()
insertCard conn owner setId (Type cls special) (playerId, _, team) =
  execute
    conn
    "INSERT INTO cards (number, player_id, set_id, user_id, team, card_class, special) \
    \VALUES ((SELECT COALESCE(MAX(CAST(number AS INTEGER)), 0) + 1 FROM cards WHERE set_id IS ?), ?, ?, ?, ?, ?, ?)"
    (setId, playerId, setId, owner, team, classText cls, specialText <$> special)

-- Inverse of parseClass in User.Auth.
classText :: Class -> Text
classText Base = "BASE"
classText Insert = "INSERT"
classText Parallel = "PARALLEL"

specialText :: Special -> Text
specialText Autograph = "AUTOGRAPH"
specialText Serial = "SERIAL"
