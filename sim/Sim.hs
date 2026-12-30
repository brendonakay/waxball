-- Season simulation: do teams with better card stats win more?
-- Usage: cabal run sim -- [seasons]
module Main where

import Control.Monad (foldM, replicateM_)
import Control.Monad.State (execStateT)
import Data.Maybe (fromMaybe)
import System.Environment (getArgs)
import Text.Printf (printf)
import Text.Read (readMaybe)
import WaxBall.Game (Player (..))
import WaxBall.Season

data Tier = High | Medium | Low
  deriving (Show, Eq, Enum, Bounded)

data Stat = Average | OnBase | Slugging | Era | AllStats
  deriving (Show, Eq, Enum, Bounded)

data Tally = Tally
  { tWins :: Int,
    tLosses :: Int,
    tRuns :: Int,
    tAllowed :: Int,
    tTitles :: Int
  }

main :: IO ()
main = do
  args <- getArgs
  let seasons = orArg 200 args
  mapM_ (experiment seasons) [minBound .. maxBound]

orArg :: Int -> [String] -> Int
orArg fallback (arg : _) = fromMaybe fallback (readMaybe arg)
orArg fallback [] = fallback

experiment :: Int -> Stat -> IO ()
experiment seasons tested = do
  let teams = [team tested tier | tier <- [minBound .. maxBound]]
  tallies <- foldM (\acc _ -> addSeason acc <$> runSeason teams) (map (const emptyTally) teams) [1 .. seasons]
  printf "\n%s varies, other stats medium (%d seasons)\n" (statLabel tested) seasons
  printf "%-7s %5s %5s %5s %5s %9s %6s %5s %5s %7s\n" "Team" "AVG" "OBP" "SLG" "ERA" "W-L" "Win%" "R/G" "RA/G" "Titles"
  mapM_ (printRow tested) (zip [minBound .. maxBound] tallies)

statLabel :: Stat -> String
statLabel Average = "Batting average"
statLabel OnBase = "On-base percentage"
statLabel Slugging = "Slugging"
statLabel Era = "Pitcher ERA"
statLabel AllStats = "Every stat"

batterAverage :: Tier -> Double
batterAverage High = 0.320
batterAverage Medium = 0.260
batterAverage Low = 0.200

-- OBP above AVG, the chance of reaching without a hit.
onBaseGap :: Tier -> Double
onBaseGap High = 0.100
onBaseGap Medium = 0.070
onBaseGap Low = 0.040

batterSlugging :: Tier -> Double
batterSlugging High = 0.550
batterSlugging Medium = 0.420
batterSlugging Low = 0.300

pitcherEra :: Tier -> Double
pitcherEra High = 2.50
pitcherEra Medium = 4.00
pitcherEra Low = 5.50

-- Only the tested stat follows the tier; the rest stay medium.
statTier :: Stat -> Tier -> Stat -> Tier
statTier tested tier stat
  | tested == stat || tested == AllStats = tier
  | otherwise = Medium

team :: Stat -> Tier -> LeagueTeam
team tested tier = LeagueTeam (fromEnum tier) (show tier) (map batter [1 .. 9]) pitcher
  where
    tierOf = statTier tested tier
    avg = batterAverage (tierOf Average)
    batter n = Player (show tier ++ " batter " ++ show n) n avg (avg + onBaseGap (tierOf OnBase)) (batterSlugging (tierOf Slugging)) Nothing
    pitcher = Player (show tier ++ " pitcher") 1 0.110 0.140 0.150 (Just (pitcherEra (tierOf Era)))

runSeason :: [LeagueTeam] -> IO SeasonState
runSeason teams = execStateT (replicateM_ (length (rounds start)) (playRound teams)) start
  where
    start = newSeasonState [(teamId t, teamName t) | t <- teams]

emptyTally :: Tally
emptyTally = Tally 0 0 0 0 0

addSeason :: [Tally] -> SeasonState -> [Tally]
addSeason tallies s = zipWith (addTeam s) [0 ..] tallies

addTeam :: SeasonState -> Int -> Tally -> Tally
addTeam s tid t =
  Tally
    { tWins = tWins t + wins ts,
      tLosses = tLosses t + losses ts,
      tRuns = tRuns t + totalRuns ts,
      tAllowed = tAllowed t + totalRunsAllowed ts,
      tTitles = tTitles t + fromEnum (champion s == Just tid)
    }
  where
    ts = teamStats tid (gameResults s)

champion :: SeasonState -> Maybe Int
champion s = case standings s of
  ((tid, _), _) : _ -> Just tid
  [] -> Nothing

printRow :: Stat -> (Tier, Tally) -> IO ()
printRow tested (tier, t) =
  printf
    "%-7s %5s %5s %5s %5.2f %9s %6s %5.2f %5.2f %7d\n"
    (show tier)
    (threeDecimals (batterAverage (tierOf Average)))
    (threeDecimals (batterAverage (tierOf Average) + onBaseGap (tierOf OnBase)))
    (threeDecimals (batterSlugging (tierOf Slugging)))
    (pitcherEra (tierOf Era))
    (show (tWins t) ++ "-" ++ show (tLosses t))
    (threeDecimals (ratio (tWins t) games))
    (ratio (tRuns t) games)
    (ratio (tAllowed t) games)
    (tTitles t)
  where
    tierOf = statTier tested tier
    games = tWins t + tLosses t

ratio :: Int -> Int -> Double
ratio _ 0 = 0
ratio n d = fromIntegral n / fromIntegral d

-- e.g. 0.32 -> ".320"
threeDecimals :: Double -> String
threeDecimals x = dropWhile (== '0') (printf "%.3f" x)
