module View.Season where

import Control.Monad (unless)
import Text.Blaze.Html5 as H
import qualified Text.Blaze.Html5.Attributes as A
import Text.Blaze.Htmx as Htmx
import User.AuthenticatedUser (AuthenticatedUser)
import View.Layout (mainLayout)
import WaxBall.Season (GameResult (..), SeasonState (..), TeamStats (..))

seasonPageToHtml :: AuthenticatedUser -> SeasonState -> Html
seasonPageToHtml user seasonState =
  mainLayout user "Season" $
    H.div $ do
      H.h1 ! A.class_ (stringValue "page-title") $ H.toHtml "Season"
      seasonContentHtml seasonState

-- HTMX fragment for /game-frame when no game is active
gameFrameSeasonFragment :: SeasonState -> Html
gameFrameSeasonFragment seasonState = do
  H.div ! A.class_ (stringValue "panel-title") $ H.toHtml "Season"
  seasonContentHtml seasonState

seasonContentHtml :: SeasonState -> Html
seasonContentHtml seasonState = do
  if currentGameNumber seasonState == 1 && null (gameResults seasonState)
    then do
      H.div ! A.class_ (stringValue "panel") $ do
        H.div ! A.class_ (stringValue "panel-title") $ H.toHtml "Ready to Play?"
        H.p ! A.class_ (stringValue "panel-note-red") $
          H.toHtml "Start a new 10-game season to begin."
        H.form ! A.action (stringValue "/start-season") ! A.method (stringValue "post") $
          H.button ! A.type_ (stringValue "submit") ! A.class_ (stringValue "btn-primary") $
            H.toHtml "Start New Season"
    else do
      -- Progress
      H.div ! A.class_ (stringValue "panel") $ do
        H.div ! A.class_ (stringValue "panel-title") $
          H.toHtml $
            "Season Progress: Game " ++ show (currentGameNumber seasonState - 1) ++ " / 10"
        let gamesPlayed = currentGameNumber seasonState - 1
            progressPct = (fromIntegral gamesPlayed / 10.0) * 100 :: Double
        H.div ! A.class_ (stringValue "progress-bar")
          $ H.div
            ! A.class_ (stringValue "progress-fill")
            ! A.style (stringValue $ "width: " ++ show progressPct ++ "%;")
          $ H.toHtml ""

      -- Standings
      H.div ! A.class_ (stringValue "panel") $ do
        H.div ! A.class_ (stringValue "panel-title") $ H.toHtml "Standings"
        H.table ! A.class_ (stringValue "data-table") $ do
          H.thead $ H.tr $ do
            H.th $ H.toHtml "Team"
            H.th $ H.toHtml "W"
            H.th $ H.toHtml "L"
            H.th $ H.toHtml "R"
            H.th $ H.toHtml "RA"
          H.tbody $ do
            H.tr $ do
              H.td $ H.toHtml "Home"
              H.td $ H.toHtml $ show $ wins (homeTeamStats seasonState)
              H.td $ H.toHtml $ show $ losses (homeTeamStats seasonState)
              H.td $ H.toHtml $ show $ totalRuns (homeTeamStats seasonState)
              H.td $ H.toHtml $ show $ totalRunsAllowed (homeTeamStats seasonState)
            H.tr $ do
              H.td $ H.toHtml "Away"
              H.td $ H.toHtml $ show $ wins (awayTeamStats seasonState)
              H.td $ H.toHtml $ show $ losses (awayTeamStats seasonState)
              H.td $ H.toHtml $ show $ totalRuns (awayTeamStats seasonState)
              H.td $ H.toHtml $ show $ totalRunsAllowed (awayTeamStats seasonState)

      -- Recent games
      unless (null (gameResults seasonState)) $
        H.div ! A.class_ (stringValue "panel") $ do
          H.div ! A.class_ (stringValue "panel-title") $ H.toHtml "Recent Games"
          mapM_ renderGameResult (take 5 $ reverse $ gameResults seasonState)

      -- Next game action
      if currentGameNumber seasonState <= 10
        then
          H.div ! A.class_ (stringValue "season-next") $
            H.form ! A.action (stringValue "/next-game") ! A.method (stringValue "post") $
              H.button ! A.type_ (stringValue "submit") ! A.class_ (stringValue "btn-primary") $
                H.toHtml $
                  "Configure Game " ++ show (currentGameNumber seasonState)
        else H.div ! A.class_ (stringValue "panel") $ do
          H.div ! A.class_ (stringValue "panel-title") $ H.toHtml "Season Complete!"
          let homeWins = wins (homeTeamStats seasonState)
              awayWins = wins (awayTeamStats seasonState)
              champion
                | homeWins > awayWins = "Home"
                | awayWins > homeWins = "Away"
                | otherwise = "Tie"
          H.p ! A.class_ (stringValue "panel-note") $
            H.toHtml $
              "Champion: " ++ champion ++ " Team"
          H.form ! A.action (stringValue "/start-season") ! A.method (stringValue "post") $
            H.button ! A.type_ (stringValue "submit") ! A.class_ (stringValue "btn-primary") $
              H.toHtml "Start New Season"

renderGameResult :: GameResult -> Html
renderGameResult result =
  H.div
    ! A.class_ (stringValue "game-result-row game-result-clickable")
    ! Htmx.hxGet (stringValue ("/game-view?game=" ++ show (gameNumber result) ++ "&step=0"))
    ! Htmx.hxTarget (stringValue "#game-shell")
    ! Htmx.hxSwap (stringValue "innerHTML")
    $ do
      H.span ! A.class_ (stringValue "winner") $
        H.toHtml $
          "Game " ++ show (gameNumber result) ++ " — " ++ show (winningTeam result) ++ " wins"
      H.span ! A.class_ (stringValue "game-result-score") $
        H.toHtml $
          show (awayTeamScore result) ++ "–" ++ show (homeTeamScore result)
