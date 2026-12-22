{-# LANGUAGE OverloadedStrings #-}

module User.Seed where

import Data.Text (Text)
import Database.SQLite.Simple

-- Assign a starter pack of Base cards to a new user.
--
-- The player roster lives in the database (seeded by the SQL migration), so the
-- starter pack reads from the players table rather than a hardcoded list. Every
-- roster player — batters and pitchers — becomes a Base card in the user's
-- collection, giving them enough cards to field a 9-batter lineup plus a pitcher
-- on the next-game page.
assignStarterPack :: Connection -> Int -> IO ()
assignStarterPack conn userId = do
  setRows <-
    query_
      conn
      "SELECT id FROM sets WHERE name = '1960 Classic Series'" ::
      IO [Only Int]
  case setRows of
    [] -> return ()
    (Only setId : _) -> do
      players <-
        query_
          conn
          "SELECT id, name, team FROM players ORDER BY id" ::
          IO [(Int, Text, Text)]
      mapM_ (assignCard conn userId setId) players

-- Insert a single Base card linking a roster player to the user.
assignCard :: Connection -> Int -> Int -> (Int, Text, Text) -> IO ()
assignCard conn userId setId (playerId, playerName, team) = do
  let cardNum = "1960-" <> playerName
  execute
    conn
    "INSERT INTO cards (number, player_id, set_id, user_id, team, card_class) VALUES (?, ?, ?, ?, ?, ?)"
    (cardNum, playerId :: Int, setId :: Int, userId :: Int, team, "BASE" :: Text)
