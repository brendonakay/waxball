-- The shared way to view a list of cards: a toolbar to sort (and optionally
-- filter by role) over a grid. Sort keys are defined once here; the server
-- renders the first key's order and the "card-browser" island
-- (ts/behaviors/cardBrowser.ts) reorders from the data-sort-* attributes.
module View.CardBrowser
  ( SortKey,
    Dir (..),
    cardBrowser,
    cardBrowserItem,
    allSorts,
    batterSorts,
    pitcherSorts,
  )
where

import Data.List (sortBy)
import Data.Maybe (isJust)
import Text.Blaze.Html5 as H
import qualified Text.Blaze.Html5.Attributes as A
import User.Auth (CardView (..))
import View.Attr (dataAttr)
import WaxBall.Card (Card (..), Class (..), Special (..), Type (..))
import qualified WaxBall.Game as G

data Dir = Asc | Desc

data SortValue = Num Double | Text String
  deriving (Eq, Ord)

-- keyDir is the best-first default; the toolbar can reverse it. A card with no
-- value (a batter's ERA) sorts last either way.
data SortKey = SortKey
  { keyId :: String,
    keyLabel :: String,
    keyDir :: Dir,
    keyAlpha :: Bool,
    keyValue :: CardView -> Maybe SortValue
  }

nameKey, rarityKey, teamKey, avgKey, obpKey, slgKey, eraKey :: SortKey
nameKey = SortKey "name" "Name" Asc True (Just . Text . G.name . player . cvCard)
rarityKey = SortKey "rarity" "Rarity" Desc False (Just . Num . rarity . cardType . cvCard)
teamKey = SortKey "team" "Team" Asc True (Just . Text . team . cvCard)
avgKey = SortKey "avg" "AVG" Desc False (Just . Num . G.battingAverage . player . cvCard)
obpKey = SortKey "obp" "OBP" Desc False (Just . Num . G.onBasePercentage . player . cvCard)
slgKey = SortKey "slg" "SLG" Desc False (Just . Num . G.sluggingPercentage . player . cvCard)
eraKey = SortKey "era" "ERA" Asc False (fmap Num . G.era . player . cvCard)

allSorts, batterSorts, pitcherSorts :: [SortKey]
allSorts = [rarityKey, nameKey, teamKey, avgKey, obpKey, slgKey, eraKey]
batterSorts = [avgKey, obpKey, slgKey, rarityKey, nameKey, teamKey]
pitcherSorts = [eraKey, rarityKey, nameKey, teamKey]

rarity :: Type -> Double
rarity (Type _ (Just Autograph)) = 5
rarity (Type _ (Just Serial)) = 4
rarity (Type Insert Nothing) = 3
rarity (Type Parallel Nothing) = 2
rarity (Type Base Nothing) = 1

-- The toolbar and grid. With `roleFilter`, a Show select narrows to batters or
-- pitchers; use it where both kinds are mixed.
cardBrowser :: [SortKey] -> Bool -> (CardView -> Html) -> [CardView] -> Html
cardBrowser keys roleFilter renderCard cvs =
  H.div ! A.class_ (stringValue "card-browser") ! dataAttr "behavior" "card-browser" $ do
    H.div ! A.class_ (stringValue "card-browser-bar") $ do
      H.div ! A.class_ (stringValue "card-browser-control") $ do
        H.span $ H.toHtml "Sort"
        H.select
          ! A.class_ (stringValue "card-browser-sort")
          ! customAttribute (stringTag "aria-label") (stringValue "Sort by")
          $ mapM_ sortOption keys
        case keys of
          key : _ ->
            H.button
              ! A.type_ (stringValue "button")
              ! A.class_ (stringValue "card-browser-dir")
              ! customAttribute (stringTag "aria-label") (stringValue "Reverse sort order")
              $ H.toHtml (dirLabel (keyAlpha key) (keyDir key))
          [] -> mempty
      if roleFilter
        then H.label ! A.class_ (stringValue "card-browser-control") $ do
          H.toHtml "Show"
          H.select ! A.class_ (stringValue "card-browser-filter") $ do
            H.option ! A.value (stringValue "all") $ H.toHtml "All"
            H.option ! A.value (stringValue "batter") $ H.toHtml "Batters"
            H.option ! A.value (stringValue "pitcher") $ H.toHtml "Pitchers"
        else mempty
    H.div ! A.class_ (stringValue "card-browser-grid") $
      mapM_ (cardBrowserItem keys renderCard) (initialOrder keys cvs)
  where
    sortOption key =
      H.option
        ! A.value (stringValue (keyId key))
        ! dataAttr "dir" (dirText (keyDir key))
        ! dataAttr "kind" (if keyAlpha key then "alpha" else "num")
        $ H.toHtml (keyLabel key)

-- One grid item. Items added to a grid later take the toolbar's current sort.
cardBrowserItem :: [SortKey] -> (CardView -> Html) -> CardView -> Html
cardBrowserItem keys renderCard cv =
  H.div
    ! A.class_ (stringValue "card-browser-item")
    ! dataAttr "role" (if isJust (cvPitching cv) then "pitcher" else "batter")
    ! sortAttrs keys cv
    $ renderCard cv

sortAttrs :: [SortKey] -> CardView -> Attribute
sortAttrs keys cv =
  mconcat [dataAttr ("sort-" ++ keyId key) (valueText v) | key <- keys, Just v <- [keyValue key cv]]
  where
    valueText (Num n) = show n
    valueText (Text t) = t

initialOrder :: [SortKey] -> [CardView] -> [CardView]
initialOrder [] cvs = cvs
initialOrder (key : _) cvs = sortBy (\a b -> compareBy (keyValue key a) (keyValue key b)) cvs
  where
    compareBy (Just x) (Just y) = case keyDir key of
      Asc -> compare x y
      Desc -> compare y x
    compareBy (Just _) Nothing = LT
    compareBy Nothing (Just _) = GT
    compareBy Nothing Nothing = EQ

-- Mirrored in ts/behaviors/cardBrowser.ts.
dirLabel :: Bool -> Dir -> String
dirLabel True Asc = "A → Z"
dirLabel True Desc = "Z → A"
dirLabel False Asc = "Low → High"
dirLabel False Desc = "High → Low"

dirText :: Dir -> String
dirText Asc = "asc"
dirText Desc = "desc"
