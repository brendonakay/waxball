module View.PastSeasons
  ( pastSeasonsPageToHtml,
  )
where

import Control.Monad (forM_)
import Data.Text (Text)
import qualified Data.Text as T
import Text.Blaze.Html5 as H
import qualified Text.Blaze.Html5.Attributes as A
import User.AuthenticatedUser (AuthenticatedUser, auId)
import View.Layout (mainLayout)
import View.Season (pageHeader, recordText, seasonVerdict)
import WaxBall.League (TeamId)
import WaxBall.Season

pastSeasonsPageToHtml :: AuthenticatedUser -> [(Int, Text, SeasonState)] -> Html
pastSeasonsPageToHtml user seasons =
  mainLayout user "Past Seasons" $
    H.div $ do
      pageHeader "Past Seasons" "/season" "Current Season"
      H.div ! A.class_ (stringValue "panel") $
        if null seasons
          then H.p ! A.class_ (stringValue "empty-state") $ H.toHtml "No past seasons yet."
          else H.table ! A.class_ (stringValue "data-table") $ do
            H.thead $ H.tr $ do
              H.th $ H.toHtml "Season"
              H.th $ H.toHtml "Started"
              H.th $ H.toHtml "Rounds"
              H.th $ H.toHtml "Result"
              H.th $ H.toHtml "Your Record"
            H.tbody $ forM_ seasons (pastSeasonRow (auId user))

pastSeasonRow :: TeamId -> (Int, Text, SeasonState) -> Html
pastSeasonRow userId (seasonId, createdAt, seasonState) =
  H.tr $ do
    H.td $ H.a ! A.href (stringValue (seasonUrl seasonId)) $ H.toHtml ("Season " ++ show seasonId)
    H.td $ H.toHtml (T.takeWhile (/= ' ') createdAt)
    H.td $ H.toHtml (show (currentRound seasonState - 1) ++ " / " ++ show (length (rounds seasonState)))
    H.td $ H.toHtml (if isSeasonComplete seasonState then seasonVerdict (standings seasonState) else "Unfinished")
    H.td $ H.toHtml (maybe "—" (const (recordText (teamStats userId (gameResults seasonState)))) (lookup userId (leagueTeams seasonState)))

seasonUrl :: Int -> String
seasonUrl seasonId = "/seasons/" ++ show seasonId
