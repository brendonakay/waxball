-- Random card and player generation, pure over a StdGen.
-- A card prefers an existing roster player and generates a new one only when
-- the roster runs short. The database side lives in User.Seed.
module WaxBall.Generator.Card
  ( Rand,
    Role (..),
    NewPlayer (..),
    CardPlayer (..),
    CardDraft (..),
    collectionBatters,
    collectionPitchers,
    drawCollection,
    draftLineup,
    randomCard,
    randomCardType,
    randomPlayer,
    shuffle,
  )
where

import Control.Monad (replicateM)
import Control.Monad.State (State, state)
import System.Random (Random, StdGen, randomR)
import WaxBall.Card (Class (..), PitchingStats (..), Special (..), Type (..))

type Rand = State StdGen

data Role = Batter | Pitcher
  deriving (Show, Eq)

-- A generated player not yet in the database.
data NewPlayer = NewPlayer
  { npName :: String,
    npNumber :: Int,
    npTeam :: String,
    npBattingAverage :: Double,
    npOnBasePercentage :: Double,
    npSluggingPercentage :: Double,
    npEra :: Maybe Double,
    npPitching :: Maybe PitchingStats
  }
  deriving (Show, Eq)

data CardPlayer a = Existing a | Generated NewPlayer
  deriving (Show, Eq)

data CardDraft a = CardDraft
  { draftPlayer :: CardPlayer a,
    draftType :: Type
  }
  deriving (Show, Eq)

collectionBatters :: Int
collectionBatters = 12

collectionPitchers :: Int
collectionPitchers = 3

lineupSize :: Int
lineupSize = 9

-- Distinct batters and pitchers drawn from the given rosters.
drawCollection :: [a] -> [a] -> Rand [CardDraft a]
drawCollection batters pitchers = do
  bs <- drawPlayers Batter collectionBatters batters
  ps <- drawPlayers Pitcher collectionPitchers pitchers
  mapM randomCard (bs ++ ps)

drawPlayers :: Role -> Int -> [a] -> Rand [CardPlayer a]
drawPlayers role n roster = do
  picked <- take n <$> shuffle roster
  generated <- replicateM (n - length picked) (randomPlayer role)
  return (map Existing picked ++ map Generated generated)

-- 9 distinct batters and a pitcher, or Nothing when the pool is too small.
draftLineup :: [a] -> [a] -> Rand (Maybe ([a], a))
draftLineup batters pitchers = do
  bs <- take lineupSize <$> shuffle batters
  ps <- shuffle pitchers
  return (lineupFrom bs ps)

lineupFrom :: [a] -> [a] -> Maybe ([a], a)
lineupFrom bs (p : _)
  | length bs == lineupSize = Just (bs, p)
lineupFrom _ _ = Nothing

randomCard :: CardPlayer a -> Rand (CardDraft a)
randomCard p = CardDraft p <$> randomCardType

randomCardType :: Rand Type
randomCardType = Type <$> randomClass <*> randomSpecial

randomClass :: Rand Class
randomClass = classForRoll <$> randomIn (1, 100)

classForRoll :: Int -> Class
classForRoll roll
  | roll <= 70 = Base
  | roll <= 85 = Parallel
  | otherwise = Insert

randomSpecial :: Rand (Maybe Special)
randomSpecial = specialForRoll <$> randomIn (1, 100)

specialForRoll :: Int -> Maybe Special
specialForRoll roll
  | roll <= 3 = Just Autograph
  | roll <= 8 = Just Serial
  | otherwise = Nothing

randomPlayer :: Role -> Rand NewPlayer
randomPlayer Batter = do
  (name, num, team) <- randomIdentity
  avg <- randomStat (0.220, 0.330)
  obp <- randomStat (avg + 0.030, avg + 0.090)
  slg <- randomStat (0.350, 0.600)
  return (NewPlayer name num team avg obp slg Nothing Nothing)
randomPlayer Pitcher = do
  (name, num, team) <- randomIdentity
  avg <- randomStat (0.090, 0.130)
  obp <- randomStat (avg + 0.020, avg + 0.040)
  slg <- randomStat (avg + 0.020, avg + 0.050)
  era <- randomRounded 2 (2.20, 5.00)
  pitching <- randomPitching
  return (NewPlayer name num team avg obp slg (Just era) (Just pitching))

randomPitching :: Rand PitchingStats
randomPitching =
  PitchingStats
    <$> randomIn (5, 20)
    <*> randomIn (3, 14)
    <*> randomIn (120, 280)
    <*> randomRounded 2 (0.95, 1.45)
    <*> (fromIntegral <$> randomIn (140, 220 :: Int))

randomIdentity :: Rand (String, Int, String)
randomIdentity = do
  first <- pick firstNames
  lastName <- pick lastNames
  num <- randomIn (1, 99)
  team <- pick teams
  return (first ++ " " ++ lastName, num, team)

firstNames :: [String]
firstNames = ["Hank", "Walt", "Lou", "Eddie", "Frank", "Roy", "Gil", "Art", "Vern", "Sal", "Buck", "Chet", "Dale", "Rudy", "Moe", "Otis"]

lastNames :: [String]
lastNames = ["Callahan", "Brennan", "Kowalski", "Delgado", "Whitfield", "Marsh", "Harlan", "Pruitt", "Lindqvist", "Moreno", "Fischer", "Doyle", "Hollis", "Tanaka", "Okafor", "Vance"]

teams :: [String]
teams = ["Angels", "Dodgers", "Braves", "Padres", "Yankees", "Phillies", "Blue Jays", "Mets", "Astros", "Rangers", "Marlins", "Orioles"]

shuffle :: [a] -> Rand [a]
shuffle [] = return []
shuffle xs = do
  i <- randomIn (0, length xs - 1)
  case splitAt i xs of
    (before, x : after) -> (x :) <$> shuffle (before ++ after)
    (before, []) -> return before

pick :: [a] -> Rand a
pick xs = (xs !!) <$> randomIn (0, length xs - 1)

randomStat :: (Double, Double) -> Rand Double
randomStat = randomRounded 3

randomRounded :: Int -> (Double, Double) -> Rand Double
randomRounded places range = roundTo places <$> randomIn range

roundTo :: Int -> Double -> Double
roundTo places x = fromIntegral (round (x * factor) :: Int) / factor
  where
    factor = 10 ^ places

randomIn :: (Random a) => (a, a) -> Rand a
randomIn range = state (randomR range)
