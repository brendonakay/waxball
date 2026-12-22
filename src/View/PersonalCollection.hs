module View.PersonalCollection where

import Text.Blaze.Html5 as H
import qualified Text.Blaze.Html5.Attributes as A
import User.Auth (CardView (..))
import User.AuthenticatedUser as AU
import View.Card (cardFlip)
import View.Layout (mainLayout)

personalCollectionPageToHtml :: AuthenticatedUser -> [CardView] -> Html
personalCollectionPageToHtml user cards =
  mainLayout user "Personal Collection" $
    H.div $ do
      H.h1 ! A.class_ (stringValue "page-title") $ H.toHtml "Personal Collection"

      -- Stats row
      H.div ! A.class_ (stringValue "pc-stats-summary") $ do
        H.div ! A.class_ (stringValue "panel pc-stat-panel") $ do
          H.div ! A.class_ (stringValue "pc-stat-panel-label") $
            H.toHtml "Total Cards"
          H.div ! A.class_ (stringValue "pc-stat-panel-value") $
            H.toHtml $
              show $
                length cards
        H.div ! A.class_ (stringValue "panel pc-stat-panel") $ do
          H.div ! A.class_ (stringValue "pc-stat-panel-label") $
            H.toHtml "Collector"
          H.div ! A.class_ (stringValue "pc-stat-panel-value-sm") $
            H.toHtml $
              AU.name user

      -- Cards grid
      if null cards
        then H.div ! A.class_ (stringValue "panel") $
          H.div ! A.class_ (stringValue "empty-state") $ do
            H.p $ H.toHtml "\9670 No Cards Yet \9670"
            H.p
              ! A.class_ (stringValue "pc-empty-hint")
              $ H.toHtml "Start a season to earn cards"
        else
          H.div ! A.class_ (stringValue "pc-cards-grid") $
            mapM_ (\cv -> cardFlip (cvCard cv) (cvPitching cv)) cards
