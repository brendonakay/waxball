-- The Store page: the global pool and the account's cards side by side. Add
-- and Release move one card between the two grids without a page reload; see
-- moveFragment.
module Store.View
  ( Move (..),
    storePageToHtml,
    moveFragment,
  )
where

import Text.Blaze.Html5 as H
import qualified Text.Blaze.Html5.Attributes as A
import Text.Blaze.Htmx as Htmx
import User.Auth (CardView (..))
import User.AuthenticatedUser (AuthenticatedUser)
import View.Card (cardFlip)
import View.CardBrowser (allSorts, cardBrowser, cardBrowserItem)
import View.Layout (mainLayout)
import View.Section (sectionHead)
import qualified WaxBall.Card as Card

-- Where a card goes: Add takes it from the pool, Release returns it.
data Move = Add | Release

storePageToHtml :: AuthenticatedUser -> Int -> [CardView] -> [CardView] -> Html
storePageToHtml user maxCards mine pool =
  mainLayout user "Store" $
    H.div $ do
      H.h1 ! A.class_ (stringValue "page-title") $ H.toHtml "Store"
      H.div ! A.id (stringValue "store-pool") ! A.class_ (stringValue "store-section") $ do
        poolHead maxCards mine pool
        cardBrowser allSorts True (storeCard Add) pool
      H.div ! A.id (stringValue "store-mine") ! A.class_ (stringValue "store-section") $ do
        mineHead maxCards mine
        cardBrowser allSorts True (storeCard Release) mine

-- Swapped into the page after a move: the main swap removes the clicked card,
-- these out-of-band pieces add it to the other grid and refresh both headers.
moveFragment :: Move -> Int -> [CardView] -> [CardView] -> CardView -> Html
moveFragment move maxCards mine pool cv = do
  H.div ! customAttribute (stringTag "hx-swap-oob") (stringValue ("beforeend:" ++ destination ++ " .card-browser-grid")) $
    cardBrowserItem allSorts (storeCard (opposite move)) cv
  poolHead maxCards mine pool ! oob
  mineHead maxCards mine ! oob
  where
    destination = case move of
      Add -> "#store-mine"
      Release -> "#store-pool"
    oob = customAttribute (stringTag "hx-swap-oob") (stringValue "true")

opposite :: Move -> Move
opposite Add = Release
opposite Release = Add

-- data-full disables every Add button through CSS, so a move only updates the header.
poolHead :: Int -> [CardView] -> [CardView] -> Html
poolHead maxCards mine pool =
  H.div ! A.id (stringValue "store-pool-head") ! fullAttr $
    sectionHead "Global Pool" note full
  where
    openSlots = maxCards - length mine
    full = openSlots <= 0
    fullAttr = if full then customAttribute (stringTag "data-full") (stringValue "") else mempty
    note
      | full = "Collection full: release a card to add one"
      | otherwise = show (length pool) ++ " available · " ++ show openSlots ++ (if openSlots == 1 then " slot open" else " slots open")

mineHead :: Int -> [CardView] -> Html
mineHead maxCards mine =
  H.div ! A.id (stringValue "store-mine-head") $
    sectionHead "Your Cards" (show (length mine) ++ " / " ++ show maxCards) False

storeCard :: Move -> CardView -> Html
storeCard move cv =
  H.div ! A.class_ (stringValue "pc-card-slot") $ do
    cardFlip (cvCard cv) (cvPitching cv)
    H.button
      ! A.type_ (stringValue "button")
      ! A.class_ (stringValue buttonClass)
      ! Htmx.hxPost (stringValue (route ++ show (Card.id (cvCard cv))))
      ! Htmx.hxTarget (stringValue "closest .card-browser-item")
      ! Htmx.hxSwap (stringValue "outerHTML")
      $ H.toHtml label
  where
    (route, label, buttonClass) = case move of
      Add -> ("/store/add/", "Add", "btn-primary store-add")
      Release -> ("/store/release/", "Release", "btn-secondary store-release")
