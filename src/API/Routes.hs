{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

module API.Routes where

import API.Handlers
  ( gameFrameHandler,
    gameViewHandler,
    gamesPageHandler,
    loginHandler,
    loginPageHandler,
    logoutHandler,
    nextSeasonGameHandler,
    personalCollectionPageHandler,
    registerHandler,
    seasonPageHandler,
    startNewSeasonHandler,
    startSeasonGameHandler,
    userPageHandler,
  )
import Database.SQLite.Simple (Connection)
import Servant
import Servant.Auth as SA
import Servant.Auth.Server (AuthResult (..), throwAll)
import qualified Servant.Auth.Server as SAS
import Servant.HTML.Blaze (HTML)
import Text.Blaze.Html (Html)
import User.AuthenticatedUser (AuthenticatedUser)
import WaiAppStatic.Storage.Filesystem (defaultWebAppSettings)
import WaiAppStatic.Types (MaxAge (NoCache), StaticSettings (..))
import WaxBall.Season (SeasonRef)

-- API Types

-- Public API (no authentication required)
type PublicAPI =
  -- / (login page)
  Get '[HTML] Html
    -- Authentication
    :<|> "login"
      :> ReqBody '[FormUrlEncoded] [(String, String)]
      :> Post '[HTML] (Headers '[Header "Set-Cookie" SAS.SetCookie, Header "HX-Redirect" String] Html)
    :<|> "register"
      :> ReqBody '[FormUrlEncoded] [(String, String)]
      :> Post '[HTML] Html
    :<|> "logout" :> Post '[HTML] Html
    -- Static assets (CSS, vendored HTMX, compiled JS bundle)
    :<|> "static" :> Raw

-- Protected API (authentication required)
type ProtectedAPI =
  Auth '[SA.Cookie] AuthenticatedUser
    :> ( -- Pages
         -- /user (user dashboard page)
         "user" :> Get '[HTML] Html
           :<|> "personal-collection" :> Get '[HTML] Html
           -- /season (dedicated season page)
           :<|> "season" :> Get '[HTML] Html
           -- /games (stub games page)
           :<|> "games" :> Get '[HTML] Html
           -- /game-frame (HTMX fragment for landing page game shell)
           :<|> "game-frame" :> Get '[HTML] Html
           --
           -- Containers & Data
           -- /start-season (start a new 10-game season)
           :<|> "start-season" :> Post '[HTML] Html
           -- /start-game (starts next game in season with the selected lineup)
           :<|> "start-game"
             :> ReqBody '[FormUrlEncoded] [(String, String)]
             :> Post '[HTML] Html
           -- /game-view (renders a completed game's board at a given log step)
           :<|> "game-view" :> QueryParam "game" Int :> QueryParam "step" Int :> Get '[HTML] Html
           -- /next-game (renders the card-based lineup selection for the next game)
           :<|> "next-game" :> Post '[HTML] Html
       )

-- Combined API
type API = PublicAPI :<|> ProtectedAPI

-- API Server Implementations

-- Public server handlers
publicServer :: Connection -> SAS.CookieSettings -> SAS.JWTSettings -> Server PublicAPI
publicServer dbConn cookieSettings jwtSettings =
  loginPageHandler
    -- Authentication
    :<|> loginHandler dbConn cookieSettings jwtSettings
    :<|> registerHandler dbConn
    :<|> logoutHandler
    :<|> serveDirectoryWith (defaultWebAppSettings "static") {ssMaxAge = NoCache}

-- Protected server handlers
protectedServer ::
  Connection ->
  SeasonRef ->
  AuthResult AuthenticatedUser ->
  Server
    ( "user" :> Get '[HTML] Html
        :<|> "personal-collection" :> Get '[HTML] Html
        :<|> "season" :> Get '[HTML] Html
        :<|> "games" :> Get '[HTML] Html
        :<|> "game-frame" :> Get '[HTML] Html
        :<|> "start-season" :> Post '[HTML] Html
        :<|> "start-game" :> ReqBody '[FormUrlEncoded] [(String, String)] :> Post '[HTML] Html
        :<|> "game-view" :> QueryParam "game" Int :> QueryParam "step" Int :> Get '[HTML] Html
        :<|> "next-game" :> Post '[HTML] Html
    )
protectedServer dbConn seasonRef (Authenticated user) =
  userPageHandler dbConn user seasonRef
    :<|> personalCollectionPageHandler dbConn user
    :<|> seasonPageHandler user seasonRef
    :<|> gamesPageHandler user
    :<|> gameFrameHandler user seasonRef
    :<|> startNewSeasonHandler dbConn user seasonRef
    :<|> startSeasonGameHandler dbConn user seasonRef
    :<|> gameViewHandler user seasonRef
    :<|> nextSeasonGameHandler dbConn user seasonRef
protectedServer _ _ _ = throwAll toLogin

-- Unauthenticated: Refresh sends page loads to login, HX-Redirect does the same for htmx requests.
toLogin :: ServerError
toLogin =
  err401
    { errHeaders =
        [ ("Refresh", "0; url=/"),
          ("HX-Redirect", "/"),
          ("Content-Type", "text/html; charset=utf-8")
        ],
      errBody = "<a href=\"/\">Session expired. Log in again.</a>"
    }

-- Combined server
server :: Connection -> SeasonRef -> SAS.CookieSettings -> SAS.JWTSettings -> Server API
server dbConn seasonRef cookieSettings jwtSettings =
  publicServer dbConn cookieSettings jwtSettings
    :<|> protectedServer dbConn seasonRef

-- Create the application with a database connection and season state
-- Note: The context will be set up in Main.hs
app :: Context '[SAS.CookieSettings, SAS.JWTSettings] -> Connection -> SeasonRef -> Application
app ctx@(cookieSettings :. jwtSettings :. EmptyContext) dbConn seasonRef =
  serveWithContext (Proxy :: Proxy API) ctx (server dbConn seasonRef cookieSettings jwtSettings)
