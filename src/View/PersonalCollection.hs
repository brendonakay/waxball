module View.PersonalCollection where

import Text.Blaze.Html5 as H
import qualified Text.Blaze.Html5.Attributes as A
import User.Auth (CardView (..))
import User.AuthenticatedUser (AuthenticatedUser)
import View.Card (cardFlip)
import View.CardBrowser (allSorts, cardBrowser)
import View.Layout (mainLayout)
import View.Section (sectionHead)

-- View only; cards are added and released in the Store.
personalCollectionPageToHtml :: AuthenticatedUser -> Int -> [CardView] -> Html
personalCollectionPageToHtml user maxCards cards =
  mainLayout user "Personal Collection" $
    H.div $ do
      H.h1 ! A.class_ (stringValue "page-title") $ H.toHtml "Personal Collection"
      sectionHead "My Cards" (show (length cards) ++ " / " ++ show maxCards) False
      if null cards
        then H.div ! A.class_ (stringValue "empty-state") $ do
          H.p $ H.toHtml "\9670 No Cards Yet \9670"
          H.p ! A.class_ (stringValue "pc-empty-hint") $ do
            H.toHtml "Add cards in the "
            H.a ! A.href (stringValue "/store") $ H.toHtml "Store"
        else cardBrowser allSorts True (\cv -> cardFlip (cvCard cv) (cvPitching cv)) cards
