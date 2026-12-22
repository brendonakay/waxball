-- Next-game lineup-selection page.
--
-- The user builds their team for the upcoming game from their personal
-- collection of cards: pick 9 batters (draggable batting order) and 1 starting
-- pitcher. The picking/ordering is handled client-side by the "lineup-builder"
-- TypeScript island (ts/behaviors/lineupBuilder.ts), which keeps two hidden
-- inputs in sync — `order` (comma-separated batter player ids, in batting order)
-- and `pitcher` (the chosen pitcher's player id) — and enables the submit button
-- once exactly 9 batters and a pitcher are chosen. The form posts to /start-game.
module View.NextGame (nextGamePageToHtml) where

import Text.Blaze.Html5 as H
import qualified Text.Blaze.Html5.Attributes as A
import User.Auth (CardView (..))
import User.AuthenticatedUser (AuthenticatedUser)
import View.Attr (dataAttr)
import View.Card (cardStats)
import View.Layout (mainLayout)
import WaxBall.Card (Card (player))
import qualified WaxBall.Game as G

-- Render a data-* attribute (e.g. dataAttr "player-id" "5" -> data-player-id="5").
nextGamePageToHtml :: AuthenticatedUser -> Int -> [CardView] -> Html
nextGamePageToHtml user gameNum cards =
  mainLayout user "Configure Game" $
    H.div ! dataAttr "behavior" "lineup-builder" $ do
      H.h1 ! A.class_ (stringValue "page-title") $
        H.toHtml $
          "Configure Game " ++ show gameNum
      H.p ! A.class_ (stringValue "ng-hint") $
        H.toHtml "Pick 9 batters and a starting pitcher. Drag to set the batting order."

      H.form
        ! A.action (stringValue "/start-game")
        ! A.method (stringValue "post")
        ! A.class_ (stringValue "nextgame-form")
        $ do
          H.div ! A.class_ (stringValue "nextgame-cols") $ do
            -- Left: the collection to pick from.
            H.div ! A.class_ (stringValue "nextgame-pool") $ do
              H.div ! A.class_ (stringValue "panel") $ do
                H.div ! A.class_ (stringValue "panel-title") $ H.toHtml "Your Collection"
                H.div ! A.class_ (stringValue "ng-card-grid") $
                  mapM_ renderSelectableCard cards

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

                -- Hidden fields the island keeps in sync; submitted to /start-game.
                H.input
                  ! A.type_ (stringValue "hidden")
                  ! A.name (stringValue "order")
                  ! A.id (stringValue "ng-order")
                H.input
                  ! A.type_ (stringValue "hidden")
                  ! A.name (stringValue "pitcher")
                  ! A.id (stringValue "ng-pitcher")

                H.button
                  ! A.type_ (stringValue "submit")
                  ! A.class_ (stringValue "btn-danger")
                  ! A.id (stringValue "ng-submit")
                  ! A.disabled (stringValue "disabled")
                  $ H.toHtml "Play Game"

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
          cardStats card (cvPitching cv)
          H.div ! A.class_ (stringValue "ng-card-badge") $ H.toHtml ""
