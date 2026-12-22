module View.Attr (dataAttr) where

import Text.Blaze.Html5 (Attribute, customAttribute, stringTag, stringValue)

dataAttr :: String -> String -> Attribute
dataAttr key val = customAttribute (stringTag ("data-" ++ key)) (stringValue val)
