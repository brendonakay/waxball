{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

-- The Store's routes, mounted at /store behind authentication in API.Routes.
module Store.API
  ( StoreAPI,
    storeServer,
  )
where

import Control.Monad.IO.Class (liftIO)
import Data.Aeson (encode, object, (.=))
import qualified Data.ByteString.Lazy.Char8 as L8
import Database.SQLite.Simple (Connection)
import Servant
import Servant.HTML.Blaze (HTML)
import Store.Pool (claimCard, fetchCardView, fetchPoolCardViews, releaseCard)
import Store.View (Move (..), moveFragment, storePageToHtml)
import Text.Blaze.Html (Html)
import User.Auth (fetchUserCardViews)
import User.AuthenticatedUser (AuthenticatedUser (..))
import User.Collection (maxCollection)

-- A failed move leaves the page as it is and shows a toast instead.
type MoveResponse = Headers '[Header "HX-Trigger" String, Header "HX-Reswap" String] Html

type StoreAPI =
  Get '[HTML] Html
    :<|> "add" :> Capture "cardId" Int :> Post '[HTML] MoveResponse
    :<|> "release" :> Capture "cardId" Int :> Post '[HTML] MoveResponse

storeServer :: Connection -> AuthenticatedUser -> Server StoreAPI
storeServer conn user =
  storePage
    :<|> moveCard Add claimCard
    :<|> moveCard Release releaseCard
  where
    storePage = do
      mine <- liftIO $ fetchUserCardViews conn (auId user)
      pool <- liftIO $ fetchPoolCardViews conn
      return $ storePageToHtml user maxCollection mine pool

    moveCard move op cardId = do
      result <- liftIO $ op conn (auId user) cardId
      moved <- liftIO $ fetchCardView conn cardId
      case (result, moved) of
        (Right (), Just cv) -> do
          mine <- liftIO $ fetchUserCardViews conn (auId user)
          pool <- liftIO $ fetchPoolCardViews conn
          return $ noHeader $ noHeader $ moveFragment move maxCollection mine pool cv
        (Left msg, _) -> return $ addHeader (toast msg) $ addHeader "none" mempty
        (Right (), Nothing) -> return $ addHeader (toast "That card no longer exists.") $ addHeader "none" mempty

toast :: String -> String
toast msg = L8.unpack (encode (object ["toast" .= object ["message" .= msg]]))
