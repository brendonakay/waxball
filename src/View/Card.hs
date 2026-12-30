-- Shared baseball-card rendering, used by both the personal-collection page and
-- the team page. The card back shows only stats the simulation reads: AVG / OBP
-- / SLG for batters, ERA for pitchers.
module View.Card
  ( cardFlip,
    cardPick,
    cardBack,
    cardTypeLabel,
    formatAverage,
  )
where

import Numeric (showFFloat)
import Text.Blaze.Html5 as H
import qualified Text.Blaze.Html5.Attributes as A
import View.Attr (dataAttr)
import WaxBall.Card as C
import WaxBall.Game as G

-- A captioned flip card: printed artwork on the front, stats on the back.
-- Hover flips it on desktop; the card-flip behavior flips it on tap.
cardFlip :: Card -> Maybe PitchingStats -> Html
cardFlip card pitching =
  H.div ! A.class_ (stringValue "pc-card-tile") $ do
    cardCaption card
    cardFlipper card pitching

cardCaption :: Card -> Html
cardCaption card =
  H.div ! A.class_ (stringValue "pc-card-caption") $ do
    H.span ! A.class_ (stringValue "pc-caption-name") $
      H.toHtml $
        G.name (player card)
    H.span ! A.class_ (stringValue "pc-caption-type") $
      H.toHtml $
        cardTypeLabel (cardType card)

cardFlipper :: Card -> Maybe PitchingStats -> Html
cardFlipper card pitching =
  H.div
    ! A.class_ (stringValue "pc-card-flip")
    ! dataAttr "behavior" "card-flip"
    ! A.tabindex (stringValue "0")
    ! A.role (stringValue "button")
    ! customAttribute (stringTag "aria-pressed") (stringValue "false")
    ! customAttribute (stringTag "aria-label") (stringValue ("Flip card: " ++ G.name (player card)))
    $ cardFaces card pitching

-- Stats face up; the team page flips it to the artwork once the card is picked.
cardPick :: Card -> Maybe PitchingStats -> Html
cardPick card pitching =
  H.div ! A.class_ (stringValue "pc-card-flip pc-card-pick") $
    cardFaces card pitching

cardFaces :: Card -> Maybe PitchingStats -> Html
cardFaces card pitching =
  H.div ! A.class_ (stringValue "pc-card-flipper") $ do
    -- Front face: the printed card artwork (face-up by default).
    H.div ! A.class_ (stringValue "pc-card-face pc-card-front") $
      H.img
        ! A.class_ (stringValue "pc-card-front-art")
        ! A.src (stringValue "/static/img/card-front.jpg")
        ! A.alt (stringValue "Baseball card")
    -- Back face: stats (revealed on flip).
    H.div ! A.class_ (stringValue "pc-card-face pc-card-back") $
      cardBack card pitching

-- The card back: a strip of card info, then the player and their game stats.
cardBack :: Card -> Maybe PitchingStats -> Html
cardBack card pitching = do
  H.div ! A.class_ (stringValue "pc-card-strip") $ do
    H.span $ H.toHtml (cardSet card)
    H.span $ H.toHtml ("#" ++ show (C.number card) ++ " " ++ cardTypeLabel (cardType card))
  H.div ! A.class_ (stringValue "pc-card-body") $ do
    H.div ! A.class_ (stringValue "pc-player-head") $ do
      H.div ! A.class_ (stringValue "pc-player-name") $ H.toHtml (G.name (player card))
      H.div ! A.class_ (stringValue "pc-player-meta") $ do
        H.span ! A.class_ (stringValue "pc-jersey") $
          H.toHtml ("#" ++ show (G.number (player card)))
        H.span ! A.class_ (stringValue "pc-team") $ H.toHtml (team card)
    case pitching of
      Just _ -> pitcherStats (player card)
      Nothing -> batterStats (player card)

batterStats :: Player -> Html
batterStats p =
  H.div ! A.class_ (stringValue "pc-stats-row") $ do
    statCell "AVG" (formatAverage (battingAverage p))
    statCell "OBP" (formatAverage (onBasePercentage p))
    statCell "SLG" (formatAverage (sluggingPercentage p))

pitcherStats :: Player -> Html
pitcherStats p =
  H.div ! A.class_ (stringValue "pc-stats-row pc-stats-row-single") $
    statCell "ERA" (maybe "-" (showFixed 2) (era p))

statCell :: String -> String -> Html
statCell label value =
  H.div ! A.class_ (stringValue "pc-stat") $ do
    H.span ! A.class_ (stringValue "pc-stat-label") $ H.toHtml label
    H.span ! A.class_ (stringValue "pc-stat-value") $ H.toHtml value

cardTypeLabel :: Type -> String
cardTypeLabel (Type Base Nothing) = "Base"
cardTypeLabel (Type Parallel Nothing) = "Parallel"
cardTypeLabel (Type Insert Nothing) = "Insert"
cardTypeLabel (Type _ (Just Autograph)) = "Auto"
cardTypeLabel (Type _ (Just Serial)) = "Serial"

-- Format a rate stat as a leading-dot three-digit string (e.g. 0.301 -> ".301").
formatAverage :: Double -> String
formatAverage avg =
  let formatted = show (round (avg * 1000) :: Int)
   in case length formatted of
        1 -> ".00" ++ formatted
        2 -> ".0" ++ formatted
        _ -> "." ++ formatted

-- Fixed-decimal formatting for ERA.
showFixed :: Int -> Double -> String
showFixed n x = showFFloat (Just n) x ""
