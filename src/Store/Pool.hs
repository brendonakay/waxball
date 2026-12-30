{-# LANGUAGE OverloadedStrings #-}

-- Moving cards between an account's collection and the unowned global pool.
module Store.Pool
  ( fetchPoolCardViews,
    fetchCardView,
    claimCard,
    releaseCard,
  )
where

import Data.Maybe (listToMaybe)
import Database.SQLite.Simple
import User.Auth (CardView, cardViewSelect, dbCardViewToCardView)
import User.Collection (maxCollection, ownedPlayerIds)

fetchPoolCardViews :: Connection -> IO [CardView]
fetchPoolCardViews conn =
  map dbCardViewToCardView <$> query_ conn (cardViewSelect <> " WHERE c.user_id IS NULL ORDER BY c.id")

fetchCardView :: Connection -> Int -> IO (Maybe CardView)
fetchCardView conn cardId =
  listToMaybe . map dbCardViewToCardView <$> query conn (cardViewSelect <> " WHERE c.id = ?") (Only cardId)

claimCard :: Connection -> Int -> Int -> IO (Either String ())
claimCard conn userId cardId = do
  owned <- ownedPlayerIds conn userId
  rows <- query conn "SELECT player_id FROM cards WHERE id = ? AND user_id IS NULL" (Only cardId)
  case canClaim owned (map fromOnly rows) of
    Left msg -> return (Left msg)
    Right () -> claimed <$> setOwner conn (Just userId) Nothing cardId
  where
    claimed True = Right ()
    claimed False = Left "That card is no longer in the pool."

-- One card per player keeps lineup picks unambiguous.
canClaim :: [Int] -> [Int] -> Either String ()
canClaim owned [playerId]
  | length owned >= maxCollection = Left "Your collection is full."
  | playerId `elem` owned = Left "You already have a card for this player."
  | otherwise = Right ()
canClaim _ _ = Left "That card is not in the pool."

releaseCard :: Connection -> Int -> Int -> IO (Either String ())
releaseCard conn userId cardId = do
  rows <-
    query
      conn
      "SELECT player_id IN (SELECT player_id FROM teams WHERE user_id = ?) \
      \FROM cards WHERE id = ? AND user_id = ?"
      (userId, cardId, userId)
  case map fromOnly rows of
    [False] -> released <$> setOwner conn Nothing (Just userId) cardId
    [True] -> return (Left "That player is on your team.")
    _ -> return (Left "That card is not in your collection.")
  where
    released True = Right ()
    released False = Left "That card is not in your collection."

-- Moves the card only if it still has the expected owner; False when another request got there first.
setOwner :: Connection -> Maybe Int -> Maybe Int -> Int -> IO Bool
setOwner conn owner expected cardId = do
  execute conn "UPDATE cards SET user_id = ? WHERE id = ? AND user_id IS ?" (owner, cardId, expected)
  (== 1) <$> changes conn
