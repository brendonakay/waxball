module View.User
  ( userPageToHtml,
    dashboardFragment,
  )
where

import Data.List (findIndex)
import Data.Maybe (isJust)
import Text.Blaze.Html5 as H
import qualified Text.Blaze.Html5.Attributes as A
import Text.Blaze.Htmx as Htmx
import User.AuthenticatedUser (AuthenticatedUser (..))
import View.Game (gameViewUrl)
import View.Layout (mainLayout)
import View.Season
import WaxBall.League (Matchup (..), TeamId)
import WaxBall.Season

-- Status strip, then the season's next step in #game-shell, where replays open.
userPageToHtml :: AuthenticatedUser -> Int -> Int -> Bool -> SeasonState -> Html
userPageToHtml user cardCount maxCards hasTeam seasonState =
  mainLayout user "Dashboard" $
    H.div $ do
      H.h1 ! A.class_ (stringValue "page-title") $ H.toHtml "Dashboard"
      H.div ! A.class_ (stringValue "status-strip") $ do
        recordTile (auId user) seasonState
        nextGameTile (auId user) seasonState
        if hasTeam
          then linkTile "/team" "Team" "Saved" "Edit lineup" False
          else linkTile "/team" "Team" "None" "Build a lineup" True
        linkTile "/personal-collection" "Collection" (show cardCount ++ " / " ++ show maxCards) "cards" False
      H.div
        ! A.id (stringValue "game-shell")
        ! Htmx.hxGet (stringValue "/game-frame")
        ! Htmx.hxTrigger (stringValue "load")
        ! Htmx.hxSwap (stringValue "innerHTML")
        ! A.class_ (stringValue "game-shell panel")
        $ H.p
          ! A.class_ (stringValue "game-shell-loading")
        $ H.toHtml "Loading..."

-- The /game-frame fragment: what to do next, then the user's recent games.
dashboardFragment :: TeamId -> Maybe Int -> SeasonState -> Html
dashboardFragment userId maybeSeasonId seasonState =
  case maybeSeasonId of
    Just seasonId | hasStarted seasonState -> do
      if isSeasonComplete seasonState
        then shellSection "Season Complete!" (completeBody seasonState)
        else shellSection ("Round " ++ show (currentRound seasonState)) (nextRoundBody userId seasonState)
      recentGames userId seasonId seasonState
    _ -> readySection

recentGames :: TeamId -> Int -> SeasonState -> Html
recentGames userId seasonId seasonState =
  if null recent
    then mempty
    else shellSection "Recent Games" $ mapM_ (renderGameResult (\n -> gameViewUrl True seasonId n 0) userId (teamLabel seasonState)) recent
  where
    userResults = teamGames userId (gameResults seasonState)
    recent = take 5 (if null userResults then gameResults seasonState else userResults)

recordTile :: TeamId -> SeasonState -> Html
recordTile userId seasonState =
  case findIndex ((== userId) . fst . fst) table of
    Just idx
      | hasStarted seasonState ->
          linkTile "/season" "Record" (recordText (snd (table !! idx))) (ordinal (idx + 1) ++ " of " ++ show (length table)) False
    _ -> linkTile "/season" "Record" "—" "Not in a season" False
  where
    table = standings seasonState

nextGameTile :: TeamId -> SeasonState -> Html
nextGameTile userId seasonState
  | not (hasStarted seasonState) = tile "Next Game" "No season" "Start one below" False
  | isSeasonComplete seasonState = tile "Next Game" "Season over" "Start a new one below" False
  | not (isJust (lookup userId (leagueTeams seasonState))) = tile "Next Game" "—" "Not in this season" False
  | otherwise =
      tile "Next Game" ("Round " ++ show (currentRound seasonState)) opponent False
  where
    opponent =
      case [m | m <- currentMatchups seasonState, userId `elem` [matchHome m, matchAway m]] of
        m : _ -> matchupText userId (teamLabel seasonState) (matchHome m) (matchAway m)
        [] -> "Bye"

tile :: String -> String -> String -> Bool -> Html
tile label value detail warn =
  H.div ! A.class_ (stringValue (tileClass warn)) $ tileBody label value detail

linkTile :: String -> String -> String -> String -> Bool -> Html
linkTile url label value detail warn =
  H.a ! A.href (stringValue url) ! A.class_ (stringValue (tileClass warn ++ " status-tile-link")) $
    tileBody label value detail

tileClass :: Bool -> String
tileClass warn = "status-tile" ++ if warn then " status-tile-warn" else ""

tileBody :: String -> String -> String -> Html
tileBody label value detail = do
  H.div ! A.class_ (stringValue "status-label") $ H.toHtml label
  H.div ! A.class_ (stringValue "status-value") $ H.toHtml value
  H.div ! A.class_ (stringValue "status-detail") $ H.toHtml detail

ordinal :: Int -> String
ordinal n = show n ++ suffix
  where
    suffix
      | n `mod` 100 `elem` [11, 12, 13] = "th"
      | n `mod` 10 == 1 = "st"
      | n `mod` 10 == 2 = "nd"
      | n `mod` 10 == 3 = "rd"
      | otherwise = "th"
