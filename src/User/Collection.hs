{-# LANGUAGE OverloadedStrings #-}

-- An account's card collection. Cards move in and out through Store.Pool.
module User.Collection
  ( maxCollection,
    ownedPlayerIds,
  )
where

import Database.SQLite.Simple

maxCollection :: Int
maxCollection = 20

ownedPlayerIds :: Connection -> Int -> IO [Int]
ownedPlayerIds conn userId =
  map fromOnly <$> query conn "SELECT player_id FROM cards WHERE user_id = ?" (Only userId)
