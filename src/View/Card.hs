-- Shared baseball-card rendering, used by both the personal-collection page and
-- the next-game selection page. The card back branches on player type: batters
-- show AVG / OBP / SLG; pitchers show a fuller line (ERA, WHIP, SO, IP, W-L)
-- plus their own AVG. Only era feeds the simulation — the rest is card flavor.
module View.Card
  ( cardFlip,
    cardStats,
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
    $ H.div ! A.class_ (stringValue "pc-card-flipper")
    $ do
      -- Front face: the printed card artwork (face-up by default).
      H.div ! A.class_ (stringValue "pc-card-face pc-card-front") $
        H.img
          ! A.class_ (stringValue "pc-card-front-art")
          ! A.src (stringValue "/static/img/card-front.jpg")
          ! A.alt (stringValue "Baseball card")
      -- Back face: stats (revealed on flip).
      H.div ! A.class_ (stringValue "pc-card-face pc-card-back") $
        cardBack card pitching

-- The stats face alone, in the same frame as the flip card.
cardStats :: Card -> Maybe PitchingStats -> Html
cardStats card pitching =
  H.div ! A.class_ (stringValue "pc-card-flip") $
    H.div ! A.class_ (stringValue "pc-card-face") $
      cardBack card pitching

-- The card back: header, photo placeholder, the type-appropriate stat block and
-- the rarity badge. Rendered standalone by the selection page.
cardBack :: Card -> Maybe PitchingStats -> Html
cardBack card pitching = do
  H.div ! A.class_ (stringValue "pc-card-header") $ do
    H.span ! A.class_ (stringValue "pc-set-name") $ H.toHtml $ C.number card
    H.span ! A.class_ (stringValue "pc-jersey") $
      H.toHtml $
        "#" ++ show (G.number (player card))
  H.div ! A.class_ (stringValue "pc-photo-area") $
    H.toHtml "\9670 PHOTO \9670"
  H.div ! A.class_ (stringValue "pc-card-body") $ do
    H.div ! A.class_ (stringValue "pc-player-name") $
      H.toHtml $
        G.name (player card)
    H.div ! A.class_ (stringValue "pc-team") $
      H.toHtml $
        team card
    case pitching of
      Just ps -> pitcherStats (player card) ps
      Nothing -> batterStats (player card)
  H.div ! A.class_ (stringValue "pc-type-badge") $
    H.toHtml $
      cardTypeLabel (cardType card)

-- Batter line: AVG / OBP / SLG.
batterStats :: Player -> Html
batterStats p =
  H.div ! A.class_ (stringValue "pc-stats-row") $ do
    statCell "AVG" (formatAverage (battingAverage p))
    statCell "OBP" (formatAverage (onBasePercentage p))
    statCell "SLG" (formatAverage (sluggingPercentage p))

-- Pitcher line: ERA / WHIP / SO on top, IP / W-L / AVG below.
pitcherStats :: Player -> PitchingStats -> Html
pitcherStats p ps = do
  H.div ! A.class_ (stringValue "pc-stats-row") $ do
    statCell "ERA" (maybe "-" (showFixed 2) (era p))
    statCell "WHIP" (showFixed 2 (psWhip ps))
    statCell "SO" (show (psStrikeouts ps))
  H.div ! A.class_ (stringValue "pc-stats-row pc-stats-row-2") $ do
    statCell "IP" (showFixed 1 (psInningsPitched ps))
    statCell "W-L" (show (psWins ps) ++ "-" ++ show (psLosses ps))
    statCell "AVG" (formatAverage (battingAverage p))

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

-- Fixed-decimal formatting for ERA / WHIP / IP.
showFixed :: Int -> Double -> String
showFixed n x = showFFloat (Just n) x ""
