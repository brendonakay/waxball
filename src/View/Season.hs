module View.Season where

import Control.Monad (forM_, when)
import Data.List (find)
import Data.Maybe (fromMaybe, isJust)
import Text.Blaze.Html5 as H
import qualified Text.Blaze.Html5.Attributes as A
import Text.Blaze.Htmx as Htmx
import User.AuthenticatedUser (AuthenticatedUser, auId)
import View.Card (formatAverage)
import View.Game (gameViewUrl)
import View.Layout (mainLayout)
import WaxBall.League (Matchup (..), TeamId)
import WaxBall.Season

seasonPageToHtml :: AuthenticatedUser -> Maybe Int -> SeasonState -> Html
seasonPageToHtml user maybeSeasonId seasonState =
  mainLayout user "Season" $
    H.div $ do
      pageHeader "Season" "/seasons" "Past Seasons"
      case maybeSeasonId of
        Just seasonId
          | hasStarted seasonState ->
              seasonDetail (auId user) "Not in this season. Save a team, then start a new season from the dashboard." seasonId seasonState
        _ -> panel readySection

pastSeasonPageToHtml :: AuthenticatedUser -> Int -> SeasonState -> Html
pastSeasonPageToHtml user seasonId seasonState =
  mainLayout user ("Season " ++ show seasonId) $
    H.div $ do
      pageHeader ("Season " ++ show seasonId) "/seasons" "Past Seasons"
      seasonDetail (auId user) "You didn't play in this season." seasonId seasonState

pageHeader :: String -> String -> String -> Html
pageHeader heading linkUrl linkText =
  H.div ! A.class_ (stringValue "page-header") $ do
    H.h1 ! A.class_ (stringValue "page-title") $ H.toHtml heading
    H.a ! A.href (stringValue linkUrl) ! A.class_ (stringValue "btn-secondary") $ H.toHtml linkText

-- Standings above, the schedule in #game-shell so replays open in its place.
seasonDetail :: TeamId -> String -> Int -> SeasonState -> Html
seasonDetail userId absentNote seasonId seasonState = do
  progressPanel seasonState
  standingsPanel absentNote userId seasonState
  H.div ! A.id (stringValue "game-shell") ! A.class_ (stringValue "game-shell panel") $
    scheduleFragment userId seasonId seasonState

-- Every round, with played games opening their replay.
scheduleFragment :: TeamId -> Int -> SeasonState -> Html
scheduleFragment userId seasonId seasonState = do
  H.div ! A.class_ (stringValue "panel-title") $ H.toHtml "Schedule"
  forM_ (zip [1 ..] (rounds seasonState)) $ \(roundNum, matchups) ->
    H.div ! A.class_ (stringValue "schedule-round") $ do
      H.div ! A.class_ (stringValue "schedule-round-title") $
        H.toHtml ("Round " ++ show roundNum ++ (if roundNum == currentRound seasonState then " · Up next" else ""))
      forM_ matchups $ \m ->
        case find (playedAs roundNum m) (gameResults seasonState) of
          Just result -> renderGameResult (\n -> gameViewUrl False seasonId n 0) userId nameOf result
          Nothing -> upcomingRow userId nameOf m
  where
    nameOf = teamLabel seasonState
    playedAs roundNum m g = roundNumber g == roundNum && homeTeamId g == matchHome m && awayTeamId g == matchAway m

upcomingRow :: TeamId -> (TeamId -> String) -> Matchup -> Html
upcomingRow userId nameOf m =
  H.div ! A.class_ (stringValue ("game-result-row" ++ userClass)) $
    H.span ! A.class_ (stringValue "game-result-label") $
      H.toHtml (matchupText userId nameOf (matchHome m) (matchAway m))
  where
    userClass = if userId `elem` [matchHome m, matchAway m] then " game-result-user" else ""

panel :: Html -> Html
panel = H.div ! A.class_ (stringValue "panel")

-- A titled block inside an existing panel, such as the dashboard's #game-shell.
shellSection :: String -> Html -> Html
shellSection heading body =
  H.div ! A.class_ (stringValue "shell-section") $ do
    H.div ! A.class_ (stringValue "panel-title") $ H.toHtml heading
    body

readySection :: Html
readySection = do
  H.div ! A.class_ (stringValue "panel-title") $ H.toHtml "Ready to Play?"
  H.p ! A.class_ (stringValue "panel-note-red") $
    H.toHtml "Every account with a saved team joins the league. At least two teams are needed."
  seasonActions [startSeasonButton, teamLink]

progressPanel :: SeasonState -> Html
progressPanel seasonState =
  H.div ! A.class_ (stringValue "panel") $ do
    H.div ! A.class_ (stringValue "panel-title") $
      H.toHtml $
        "Season Progress: Round " ++ show played ++ " / " ++ show total
    H.div ! A.class_ (stringValue "progress-bar")
      $ H.div
        ! A.class_ (stringValue "progress-fill")
        ! A.style (stringValue $ "width: " ++ show progressPct ++ "%;")
      $ H.toHtml ""
    when (isSeasonComplete seasonState) $
      H.p ! A.class_ (stringValue "season-verdict") $
        H.toHtml (seasonVerdict (standings seasonState))
  where
    played = currentRound seasonState - 1
    total = length (rounds seasonState)
    progressPct = fromIntegral played / fromIntegral total * 100 :: Double

standingsPanel :: String -> TeamId -> SeasonState -> Html
standingsPanel absentNote userId seasonState =
  H.div ! A.class_ (stringValue "panel") $ do
    H.div ! A.class_ (stringValue "panel-title") $ H.toHtml "Standings"
    case lookup userId (leagueTeams seasonState) of
      Just userTeam ->
        H.div ! A.class_ (stringValue "season-summary") $ do
          summaryStat "Team" userTeam
          summaryStat "Record" (recordText userStats)
          summaryStat "Run Diff" (signedDiff userStats)
          summaryStat "Streak" (streakText userId userResults)
      Nothing ->
        H.p ! A.class_ (stringValue "panel-note") $
          H.toHtml absentNote
    H.table ! A.class_ (stringValue "data-table") $ do
      H.thead $ H.tr $ do
        H.th $ H.toHtml "Team"
        H.th $ H.toHtml "W"
        H.th $ H.toHtml "L"
        H.th $ H.toHtml "PCT"
        H.th $ H.toHtml "R"
        H.th $ H.toHtml "RA"
      H.tbody $ mapM_ (standingsRow userId) (standings seasonState)
  where
    userResults = teamGames userId (gameResults seasonState)
    userStats = teamStats userId userResults

summaryStat :: String -> String -> Html
summaryStat label value =
  H.div ! A.class_ (stringValue "season-stat") $ do
    H.div ! A.class_ (stringValue "season-stat-label") $ H.toHtml label
    H.div ! A.class_ (stringValue "season-stat-value") $ H.toHtml value

standingsRow :: TeamId -> ((TeamId, String), TeamStats) -> Html
standingsRow userId ((tid, name), ts) =
  H.tr ! A.class_ (stringValue rowClass) $ do
    H.td $ H.toHtml name
    H.td $ H.toHtml $ show $ wins ts
    H.td $ H.toHtml $ show $ losses ts
    H.td $ H.toHtml $ winPct ts
    H.td $ H.toHtml $ show $ totalRuns ts
    H.td $ H.toHtml $ show $ totalRunsAllowed ts
  where
    rowClass = if tid == userId then "standings-user" else ""

nextRoundBody :: TeamId -> SeasonState -> Html
nextRoundBody userId seasonState = do
  forM_ (currentMatchups seasonState) (upcomingRow userId (teamLabel seasonState))
  if isJust (lookup userId (leagueTeams seasonState))
    then seasonActions [playRoundButton (currentRound seasonState), teamLink]
    else seasonActions [teamLink]

completeBody :: SeasonState -> Html
completeBody seasonState = do
  H.p ! A.class_ (stringValue "panel-note") $ H.toHtml (seasonVerdict (standings seasonState))
  seasonActions [startSeasonButton, teamLink]

renderGameResult :: (Int -> String) -> TeamId -> (TeamId -> String) -> GameResult -> Html
renderGameResult replayUrl userId nameOf result =
  H.div
    ! A.class_ (stringValue "game-result-row game-result-clickable")
    ! Htmx.hxGet (stringValue (replayUrl (gameNumber result)))
    ! Htmx.hxTarget (stringValue "#game-shell")
    ! Htmx.hxSwap (stringValue "innerHTML")
    $ do
      when (isJust (sideOf userId result)) $ resultBadge (teamWon userId result)
      H.span ! A.class_ (stringValue "game-result-label") $ do
        H.toHtml $ "Game " ++ show (gameNumber result) ++ " · "
        if isJust (sideOf userId result)
          then H.toHtml (matchupText userId nameOf (homeTeamId result) (awayTeamId result))
          else neutralMatchup nameOf result
      H.span ! A.class_ (stringValue "game-result-score") $
        H.toHtml $
          "H " ++ show (homeTeamScore result) ++ " – A " ++ show (awayTeamScore result)

-- For a game the user did not play, the winner carries the W badge.
neutralMatchup :: (TeamId -> String) -> GameResult -> Html
neutralMatchup nameOf result = do
  teamWithResult AwayTeam (awayTeamId result)
  H.toHtml " at "
  teamWithResult HomeTeam (homeTeamId result)
  where
    teamWithResult side tid = do
      H.toHtml (nameOf tid)
      when (winningTeam result == side) $ H.toHtml " " >> resultBadge True

resultBadge :: Bool -> Html
resultBadge True = H.span ! A.class_ (stringValue "result-badge result-win") $ H.toHtml "W"
resultBadge False = H.span ! A.class_ (stringValue "result-badge result-loss") $ H.toHtml "L"

-- From the user's side when they play in the game, e.g. "Away at bob".
matchupText :: TeamId -> (TeamId -> String) -> TeamId -> TeamId -> String
matchupText userId nameOf home away
  | userId == home = "Home vs " ++ nameOf away
  | userId == away = "Away at " ++ nameOf home
  | otherwise = nameOf away ++ " at " ++ nameOf home

teamLabel :: SeasonState -> TeamId -> String
teamLabel seasonState tid = fromMaybe "?" (lookup tid (leagueTeams seasonState))

seasonActions :: [Html] -> Html
seasonActions actions = H.div ! A.class_ (stringValue "season-next season-actions") $ sequence_ actions

startSeasonButton :: Html
startSeasonButton =
  H.form ! A.action (stringValue "/start-season") ! A.method (stringValue "post") $
    H.button ! A.type_ (stringValue "submit") ! A.class_ (stringValue "btn-primary") $
      H.toHtml "Start New Season"

playRoundButton :: Int -> Html
playRoundButton roundNum =
  H.form ! A.action (stringValue "/play-round") ! A.method (stringValue "post") $
    H.button ! A.type_ (stringValue "submit") ! A.class_ (stringValue "btn-primary") $
      H.toHtml $
        "Play Round " ++ show roundNum

teamLink :: Html
teamLink =
  H.a ! A.href (stringValue "/team") ! A.class_ (stringValue "btn-secondary") $
    H.toHtml "Edit Team"

recordText :: TeamStats -> String
recordText ts = show (wins ts) ++ "–" ++ show (losses ts)

winPct :: TeamStats -> String
winPct ts
  | games == 0 = ".000"
  | wins ts == games = "1.000"
  | otherwise = formatAverage (fromIntegral (wins ts) / fromIntegral games)
  where
    games = wins ts + losses ts

signedDiff :: TeamStats -> String
signedDiff ts
  | diff > 0 = "+" ++ show diff
  | otherwise = show diff
  where
    diff = totalRuns ts - totalRunsAllowed ts

-- Results are newest first; e.g. "W2" for two straight wins.
streakText :: TeamId -> [GameResult] -> String
streakText _ [] = "—"
streakText userId results@(latest : _) =
  letter ++ show (length (takeWhile ((== won) . teamWon userId) results))
  where
    won = teamWon userId latest
    letter = if won then "W" else "L"

seasonVerdict :: [((TeamId, String), TeamStats)] -> String
seasonVerdict (((_, leader), top) : (_, second) : _)
  | wins top == wins second = "The season ended in a tie for first."
  | otherwise = leader ++ " wins the league."
seasonVerdict _ = "The season is over."
