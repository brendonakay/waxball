{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

module User.Auth where

import Crypto.Hash (Digest, SHA256, hash)
import Data.ByteArray (convert)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Base64 as B64
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Database.SQLite.Simple
import GHC.Generics
import User.AuthenticatedUser (AuthenticatedUser (..))
import User.Seed (assignRandomCollection)
import WaxBall.Card (Card (..), Class (..), PitchingStats (..), Special (..), Type (..))
import WaxBall.Game (Player)
import qualified WaxBall.Game as Game

-- Database user representation
data DbUser = DbUser
  { dbUserId :: Int,
    dbUsername :: Text,
    dbEmail :: Text,
    dbPassword :: Text
  }
  deriving (Show, Eq, Generic)

instance FromRow DbUser where
  fromRow = DbUser <$> field <*> field <*> field <*> field

-- FromRow instance for Player (reads name, number, batting_average, obp, slg, era)
instance FromRow Player where
  fromRow = Game.Player <$> field <*> field <*> field <*> field <*> field <*> field

-- Load season teams from the seeded player data.
-- Position players (era IS NULL) are split in insertion order: first 9 = home, next 9 = away.
-- Pitchers (era IS NOT NULL) are assigned in insertion order: first = home, second = away.
loadSeasonTeams :: Connection -> IO ([Game.Player], [Game.Player], Game.Player, Game.Player)
loadSeasonTeams conn = do
  batters <-
    query_
      conn
      "SELECT name, number, batting_average, on_base_percentage, slugging_percentage, era \
      \FROM players WHERE era IS NULL ORDER BY id" ::
      IO [Game.Player]
  pitchers <-
    query_
      conn
      "SELECT name, number, batting_average, on_base_percentage, slugging_percentage, era \
      \FROM players WHERE era IS NOT NULL ORDER BY id" ::
      IO [Game.Player]
  let homeTeam = take 9 batters
      awayTeam = take 9 (drop 9 batters)
      homePitcher = head pitchers
      awayPitcher = pitchers !! 1
  return (homeTeam, awayTeam, homePitcher, awayPitcher)

-- Helper function to parse Special from database text
parseSpecial :: Maybe Text -> Maybe Special
parseSpecial Nothing = Nothing
parseSpecial (Just "AUTOGRAPH") = Just Autograph
parseSpecial (Just "SERIAL") = Just Serial
parseSpecial _ = Nothing

-- Helper function to parse Class from database text
parseClass :: Text -> Class
parseClass "BASE" = Base
parseClass "INSERT" = Insert
parseClass "PARALLEL" = Parallel
parseClass _ = Base -- Default fallback

-- A card paired with its player's DB id and (for pitchers) the display-only
-- pitching flavor stats. Used by both the personal-collection page and the
-- next-game selection page: the player id is posted back to build a lineup, and
-- the pitching stats drive the pitcher-card rendering.
data CardView = CardView
  { cvPlayerId :: Int,
    cvCard :: Card,
    cvPitching :: Maybe PitchingStats
  }
  deriving (Show, Eq, Generic)

-- Database row backing a CardView: the card columns flattened together with the
-- joined player's columns (including the nullable pitching flavor stats).
data DbCardView = DbCardView
  { dcvCardId :: Int,
    dcvCardNumber :: Text,
    dcvCardTeam :: Text,
    dcvCardClass :: Text,
    dcvCardSpecial :: Maybe Text,
    dcvPlayerId :: Int,
    dcvPlayerName :: Text,
    dcvPlayerNumber :: Int,
    dcvBattingAverage :: Double,
    dcvOnBasePercentage :: Double,
    dcvSluggingPercentage :: Double,
    dcvEra :: Maybe Double,
    dcvWins :: Maybe Int,
    dcvLosses :: Maybe Int,
    dcvStrikeouts :: Maybe Int,
    dcvWhip :: Maybe Double,
    dcvInningsPitched :: Maybe Double
  }
  deriving (Show, Eq, Generic)

instance FromRow DbCardView where
  fromRow =
    DbCardView
      <$> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field
      <*> field

-- Convert a DbCardView to a CardView. A player with an era is a pitcher, so its
-- pitching flavor stats are surfaced; position players get Nothing.
dbCardViewToCardView :: DbCardView -> CardView
dbCardViewToCardView d =
  CardView
    { cvPlayerId = dcvPlayerId d,
      cvCard =
        Card
          { WaxBall.Card.id = dcvCardId d,
            WaxBall.Card.number = T.unpack $ dcvCardNumber d,
            player =
              Game.Player
                { Game.name = T.unpack $ dcvPlayerName d,
                  Game.number = dcvPlayerNumber d,
                  Game.battingAverage = dcvBattingAverage d,
                  Game.onBasePercentage = dcvOnBasePercentage d,
                  Game.sluggingPercentage = dcvSluggingPercentage d,
                  Game.era = dcvEra d
                },
            team = T.unpack $ dcvCardTeam d,
            cardType = Type (parseClass $ dcvCardClass d) (parseSpecial $ dcvCardSpecial d)
          },
      cvPitching = case dcvEra d of
        Just _ ->
          Just $
            PitchingStats
              { psWins = fromMaybe 0 (dcvWins d),
                psLosses = fromMaybe 0 (dcvLosses d),
                psStrikeouts = fromMaybe 0 (dcvStrikeouts d),
                psWhip = fromMaybe 0 (dcvWhip d),
                psInningsPitched = fromMaybe 0 (dcvInningsPitched d)
              }
        Nothing -> Nothing
    }

-- Login credentials
data LoginCredentials = LoginCredentials
  { loginUsername :: Text,
    loginPassword :: Text
  }
  deriving (Show, Eq, Generic)

-- Registration data
data RegisterData = RegisterData
  { regUsername :: Text,
    regEmail :: Text,
    regPassword :: Text
  }
  deriving (Show, Eq, Generic)

-- Hash a password using SHA256 and encode as Base64
hashPassword :: Text -> Text
hashPassword password =
  let bytes = TE.encodeUtf8 password
      digest = hash bytes :: Digest SHA256
      hashBytes = convert digest :: ByteString
      base64Hash = B64.encode hashBytes
   in TE.decodeUtf8 base64Hash

-- Verify a password against a hash
verifyPassword :: Text -> Text -> Bool
verifyPassword password hashedPassword = hashPassword password == hashedPassword

-- Create a new user in the database and assign a random card collection
createUser :: Connection -> RegisterData -> IO (Either String Int)
createUser conn regData = do
  let hashedPwd = hashPassword (regPassword regData)
  _ <-
    execute
      conn
      "INSERT INTO users (username, email, password) VALUES (?, ?, ?)"
      (regUsername regData, regEmail regData, hashedPwd)
  lastId <- lastInsertRowId conn
  let userId = fromIntegral lastId
  assignRandomCollection conn userId
  return $ Right userId

-- Find user by username
findUserByUsername :: Connection -> Text -> IO (Maybe DbUser)
findUserByUsername conn username = do
  users <- query conn "SELECT id, username, email, password FROM users WHERE username = ?" (Only username)
  case users of
    [user] -> return $ Just user
    _ -> return Nothing

-- Fetch a user's personal collection as CardViews (card + player id + pitching
-- flavor stats). Shared by the personal-collection page and the next-game
-- selection page.
fetchUserCardViews :: Connection -> Int -> IO [CardView]
fetchUserCardViews conn userId = do
  rows <-
    query
      conn
      "SELECT c.id, c.number, c.team, c.card_class, c.special, \
      \       p.id, p.name, p.number, p.batting_average, p.on_base_percentage, p.slugging_percentage, \
      \       p.era, p.wins, p.losses, p.strikeouts, p.whip, p.innings_pitched \
      \FROM cards c \
      \JOIN players p ON c.player_id = p.id \
      \WHERE c.user_id = ?"
      (Only userId)
  return $ map dbCardViewToCardView rows

-- Player ids on cards outside the user's collection, excluding any player the
-- user owns, split into (batters, pitchers). The opponent drafts from these.
fetchOpponentPool :: Connection -> Int -> IO ([Int], [Int])
fetchOpponentPool conn userId = do
  rows <-
    query
      conn
      "SELECT DISTINCT p.id, p.era IS NOT NULL \
      \FROM cards c \
      \JOIN players p ON c.player_id = p.id \
      \WHERE (c.user_id IS NULL OR c.user_id <> ?) \
      \AND p.id NOT IN (SELECT player_id FROM cards WHERE user_id = ?)"
      (userId, userId) ::
      IO [(Int, Bool)]
  return ([pid | (pid, False) <- rows], [pid | (pid, True) <- rows])

-- Load players by id, preserving the given order. Used to rebuild a chosen
-- batting lineup (and starting pitcher) from the ids posted by the next-game
-- page. era is read, so a selected pitcher keeps its ERA for the simulation.
loadPlayersByIds :: Connection -> [Int] -> IO [Player]
loadPlayersByIds conn ids = concat <$> mapM loadOne ids
  where
    loadOne pid =
      query
        conn
        "SELECT name, number, batting_average, on_base_percentage, slugging_percentage, era \
        \FROM players WHERE id = ?"
        (Only pid) ::
        IO [Player]

-- Authenticate user with credentials
authenticateUser :: Connection -> LoginCredentials -> IO (Maybe AuthenticatedUser)
authenticateUser conn creds = do
  maybeUser <- findUserByUsername conn (loginUsername creds)
  case maybeUser of
    Nothing -> return Nothing
    Just dbUser ->
      if verifyPassword (loginPassword creds) (dbPassword dbUser)
        then do
          -- Create user without loading cards - cards will be loaded when needed
          let authUser =
                User
                  { auId = dbUserId dbUser,
                    User.AuthenticatedUser.name = T.unpack $ dbUsername dbUser,
                    User.AuthenticatedUser.email = T.unpack $ dbEmail dbUser,
                    personalCollection = [] -- Empty collection, will be loaded separately
                  }
          return $ Just authUser
        else return Nothing

-- Check if username exists
usernameExists :: Connection -> Text -> IO Bool
usernameExists conn username = do
  users <- query conn "SELECT COUNT(*) FROM users WHERE username = ?" (Only username)
  case users of
    [Only count] -> return (count > (0 :: Int))
    _ -> return False

-- Check if email exists
emailExists :: Connection -> Text -> IO Bool
emailExists conn email = do
  users <- query conn "SELECT COUNT(*) FROM users WHERE email = ?" (Only email)
  case users of
    [Only count] -> return (count > (0 :: Int))
    _ -> return False

-- Validate registration data
-- TODO: This whole damn thing needs to be way more robust
validateRegistration :: Connection -> RegisterData -> IO (Either String ())
validateRegistration conn regData = do
  case () of
    _
      | T.length (regUsername regData) < 3 ->
          return $ Left "Username must be at least 3 characters"
      | T.length (regPassword regData) < 6 ->
          return $ Left "Password must be at least 6 characters"
      | not $ T.isInfixOf "@" (regEmail regData) ->
          return $ Left "Invalid email format"
      | otherwise -> do
          usernameInUse <- usernameExists conn (regUsername regData)
          if usernameInUse
            then return $ Left "Username already exists"
            else do
              emailInUse <- emailExists conn (regEmail regData)
              if emailInUse
                then return $ Left "Email already exists"
                else return $ Right ()
