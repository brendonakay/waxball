{-# LANGUAGE OverloadedStrings #-}

-- Development-only clean slate on server start. Never run in production.
module User.DevReset (resetDevData) where

import Data.Text (Text)
import Database.SQLite.Simple
import User.Auth (CardView (..), fetchUserCardViews)
import User.Seed (assignRandomCollection, regenerateCards)
import User.Team (saveTeam)

-- Bot accounts can't log in: no password hashes to "!".
botAccounts :: [Text]
botAccounts = ["Rookies", "Barnstormers", "Ironmen"]

botEmailDomain :: Text
botEmailDomain = "@bots.waxball"

-- Rerolls every card and drafts each bot a fresh team. Bots keep their
-- accounts so saved seasons still point at them.
resetDevData :: Connection -> IO ()
resetDevData conn = do
  regenerateCards conn
  mapM_ (draftBot conn) botAccounts

draftBot :: Connection -> Text -> IO ()
draftBot conn botName = do
  botId <- botAccount conn botName
  assignRandomCollection conn botId
  cards <- fetchUserCardViews conn botId
  case botLineup cards of
    Just (batterIds, pitcherId) -> saveTeam conn botId batterIds pitcherId
    Nothing -> return ()

botLineup :: [CardView] -> Maybe ([Int], Int)
botLineup cards =
  case [cvPlayerId cv | cv <- cards, cvPitching cv /= Nothing] of
    pitcherId : _ | length batterIds == 9 -> Just (batterIds, pitcherId)
    _ -> Nothing
  where
    batterIds = take 9 [cvPlayerId cv | cv <- cards, cvPitching cv == Nothing]

botAccount :: Connection -> Text -> IO Int
botAccount conn botName = do
  existing <- query conn "SELECT id FROM users WHERE email = ?" (Only email)
  case existing of
    Only botId : _ -> return botId
    [] -> do
      execute conn "INSERT INTO users (username, email, password) VALUES (?, ?, '!')" (botName, email)
      fromIntegral <$> lastInsertRowId conn
  where
    email = botName <> botEmailDomain
