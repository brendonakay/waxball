-- Team page: the account's saved league lineup.
--
-- The user builds their team from their personal collection of cards: pick 9
-- batters (draggable batting order) and 1 starting pitcher. The picking/ordering
-- is handled client-side by the "lineup-builder" TypeScript island
-- (ts/behaviors/lineupBuilder.ts), which keeps two hidden inputs in sync —
-- `order` (comma-separated batter player ids, in batting order) and `pitcher`
-- (the chosen pitcher's player id) — and enables the submit button once exactly
-- 9 batters and a pitcher are chosen. The form posts to /team. The saved team
-- is rendered into those inputs so the island can restore it. Batters and
-- pitchers sit in separate panels, each a View.CardBrowser.
module View.Team (teamPageToHtml) where

import Data.List (intercalate)
import Data.Maybe (isJust, isNothing)
import Text.Blaze.Html5 as H
import qualified Text.Blaze.Html5.Attributes as A
import User.Auth (CardView (..))
import User.AuthenticatedUser (AuthenticatedUser)
import View.Attr (dataAttr)
import View.Card (cardPick)
import View.CardBrowser (SortKey, batterSorts, cardBrowser, pitcherSorts)
import View.Layout (mainLayout)
import WaxBall.Card (Card (player))
import qualified WaxBall.Game as G

teamPageToHtml :: AuthenticatedUser -> [CardView] -> Maybe ([Int], Int) -> Html
teamPageToHtml user cards saved =
  mainLayout user "Team" $
    H.div ! dataAttr "behavior" "lineup-builder" $ do
      H.h1 ! A.class_ (stringValue "page-title") $ H.toHtml "Your Team"
      H.p ! A.class_ (stringValue "ng-hint") $
        H.toHtml "Pick 9 batters and a starting pitcher. Drag to set the batting order. Your team plays every league game."

      H.form
        ! A.action (stringValue "/team")
        ! A.method (stringValue "post")
        ! A.class_ (stringValue "nextgame-form")
        $ do
          H.div ! A.class_ (stringValue "nextgame-cols") $ do
            -- Left: the collection to pick from.
            H.div ! A.class_ (stringValue "nextgame-pool") $ do
              cardPanel "Batters & Fielders" batterSorts batters
              cardPanel "Pitchers" pitcherSorts pitchers

            -- Right: the lineup being built (populated by the island).
            H.div ! A.class_ (stringValue "nextgame-lineup") $ do
              H.div ! A.class_ (stringValue "panel") $ do
                H.div ! A.class_ (stringValue "panel-title") $ H.toHtml "Batting Order"
                H.ol
                  ! A.class_ (stringValue "ng-lineup")
                  ! A.id (stringValue "ng-lineup")
                  $ H.toHtml ""
                H.p ! A.class_ (stringValue "ng-lineup-empty") $
                  H.toHtml "No batters selected yet."

                H.div ! A.class_ (stringValue "panel-title ng-pitcher-title") $
                  H.toHtml "Starting Pitcher"
                H.div
                  ! A.class_ (stringValue "ng-pitcher-slot")
                  ! A.id (stringValue "ng-pitcher-slot")
                  $ H.span ! A.class_ (stringValue "ng-pitcher-empty")
                  $ H.toHtml "No pitcher selected."

                -- Hidden fields the island keeps in sync; submitted to /team.
                H.input
                  ! A.type_ (stringValue "hidden")
                  ! A.name (stringValue "order")
                  ! A.id (stringValue "ng-order")
                  ! A.value (stringValue (maybe "" (savedOrder . fst) saved))
                H.input
                  ! A.type_ (stringValue "hidden")
                  ! A.name (stringValue "pitcher")
                  ! A.id (stringValue "ng-pitcher")
                  ! A.value (stringValue (maybe "" (show . snd) saved))

                H.button
                  ! A.type_ (stringValue "submit")
                  ! A.class_ (stringValue "btn-danger")
                  ! A.id (stringValue "ng-submit")
                  ! A.disabled (stringValue "disabled")
                  $ H.toHtml "Save Team"
  where
    pitchers = [cv | cv <- cards, isJust (cvPitching cv)]
    batters = [cv | cv <- cards, isNothing (cvPitching cv)]

cardPanel :: String -> [SortKey] -> [CardView] -> Html
cardPanel heading sorts cvs =
  H.div ! A.class_ (stringValue "panel") $ do
    H.div ! A.class_ (stringValue "panel-title") $
      H.toHtml (heading ++ " (" ++ show (length cvs) ++ ")")
    if null cvs
      then H.p ! A.class_ (stringValue "panel-note") $ H.toHtml "None in your collection."
      else cardBrowser sorts False renderSelectableCard cvs

savedOrder :: [Int] -> String
savedOrder = intercalate "," . fmap show

-- A selectable card tile: the card's stats face wrapped with the data attributes
-- the island needs to add it to the lineup or pitcher slot, plus a "picked" badge
-- overlay.
renderSelectableCard :: CardView -> Html
renderSelectableCard cv =
  let card = cvCard cv
      p = player card
      playerType = maybe "batter" (const "pitcher") (cvPitching cv)
   in H.div
        ! A.class_ (stringValue ("ng-card ng-card-" ++ playerType))
        ! dataAttr "player-id" (show (cvPlayerId cv))
        ! dataAttr "player-type" playerType
        ! dataAttr "player-name" (G.name p)
        $ do
          cardPick card (cvPitching cv)
          H.div ! A.class_ (stringValue "ng-card-badge") $ H.toHtml ""
