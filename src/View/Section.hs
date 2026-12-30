-- A slim section header over a card grid: a title, with a note on the right.
module View.Section (sectionHead) where

import Text.Blaze.Html5 as H
import qualified Text.Blaze.Html5.Attributes as A

sectionHead :: String -> String -> Bool -> Html
sectionHead heading note warn =
  H.div ! A.class_ (stringValue "pc-section-head") $ do
    H.span ! A.class_ (stringValue "pc-section-title") $ H.toHtml heading
    H.span ! A.class_ (stringValue (if warn then "pc-section-note pc-section-warn" else "pc-section-note")) $
      H.toHtml note
