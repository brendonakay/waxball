-- League scheduling, pure. Each account with a saved team is one team.
module WaxBall.League
  ( TeamId,
    Matchup (..),
    seasonRounds,
    schedule,
  )
where

type TeamId = Int

data Matchup = Matchup
  { matchHome :: TeamId,
    matchAway :: TeamId
  }
  deriving (Show, Eq)

seasonRounds :: Int
seasonRounds = 10

-- Cycles a round robin and swaps home and away every other round, so teams travel.
schedule :: [TeamId] -> [[Matchup]]
schedule ids
  | length ids < 2 = []
  | otherwise = zipWith travel [0 ..] (take seasonRounds (cycle (roundRobin ids)))

travel :: Int -> [(TeamId, TeamId)] -> [Matchup]
travel roundIndex = map toMatchup
  where
    toMatchup (a, b)
      | even roundIndex = Matchup a b
      | otherwise = Matchup b a

-- Circle method; a Nothing slot is a bye.
roundRobin :: [TeamId] -> [[(TeamId, TeamId)]]
roundRobin ids = [pairsOf (rotate r slots) | r <- [0 .. length slots - 2]]
  where
    slots = map Just ids ++ [Nothing | odd (length ids)]

rotate :: Int -> [a] -> [a]
rotate _ [] = []
rotate r (fixed : rest) = fixed : drop k rest ++ take k rest
  where
    k = r `mod` length rest

pairsOf :: [Maybe TeamId] -> [(TeamId, TeamId)]
pairsOf slots = [(a, b) | (Just a, Just b) <- zip front (reverse back)]
  where
    (front, back) = splitAt (length slots `div` 2) slots
