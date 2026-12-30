{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeOperators #-}

module API.Routes where

import API.Handlers
  ( gameFrameHandler,
    gameViewHandler,
    loginHandler,
    loginPageHandler,
    logoutHandler,
    pastSeasonHandler,
    pastSeasonsHandler,
    personalCollectionPageHandler,
    playRoundHandler,
    registerHandler,
    saveTeamHandler,
    seasonPageHandler,
    seasonScheduleHandler,
    startNewSeasonHandler,
    teamPageHandler,
    userPageHandler,
  )
import Database.SQLite.Simple (Connection)
import Servant
import Servant.Auth as SA
import Servant.Auth.Server (AuthResult (..), throwAll)
import qualified Servant.Auth.Server as SAS
import Servant.HTML.Blaze (HTML)
import Store.API (StoreAPI, storeServer)
import Text.Blaze.Html (Html)
import User.AuthenticatedUser (AuthenticatedUser)
import WaiAppStatic.Storage.Filesystem (defaultWebAppSettings)
import WaiAppStatic.Types (MaxAge (NoCache), StaticSettings (..))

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
type ProtectedAPI = Auth '[SA.Cookie] AuthenticatedUser :> ProtectedRoutes

type ProtectedRoutes =
  -- Pages
  -- /user (user dashboard page)
  "user" :> Get '[HTML] Html
    :<|> "personal-collection" :> Get '[HTML] Html
    -- /season (dedicated season page)
    :<|> "season" :> Get '[HTML] Html
    -- /seasons, /seasons/:id and any season's schedule fragment
    :<|> "seasons" :> Get '[HTML] Html
    :<|> "seasons" :> Capture "seasonId" Int :> Get '[HTML] Html
    :<|> "seasons" :> Capture "seasonId" Int :> "games" :> Get '[HTML] Html
    -- /store (move cards between the collection and the global pool)
    :<|> "store" :> StoreAPI
    -- /game-frame (the dashboard's #game-shell fragment)
    :<|> "game-frame" :> Get '[HTML] Html
    -- /team (lineup builder for the account's league team)
    :<|> "team" :> Get '[HTML] Html
    --
    -- Containers & Data
    -- /team (saves the selected lineup as the account's team)
    :<|> "team"
      :> ReqBody '[FormUrlEncoded] [(String, String)]
      :> Post '[HTML] Html
    -- /start-season (start a league season with every saved team)
    :<|> "start-season" :> Post '[HTML] Html
    -- /play-round (simulates every game in the current round)
    :<|> "play-round" :> Post '[HTML] Html
    -- /game-view (renders a completed game's board at a given log step)
    :<|> "game-view" :> QueryParam "season" Int :> QueryParam "game" Int :> QueryParam "step" Int :> QueryFlag "dashboard" :> Get '[HTML] Html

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
protectedServer :: Connection -> AuthResult AuthenticatedUser -> Server ProtectedRoutes
protectedServer dbConn (Authenticated user) =
  userPageHandler dbConn user
    :<|> personalCollectionPageHandler dbConn user
    :<|> seasonPageHandler dbConn user
    :<|> pastSeasonsHandler dbConn user
    :<|> pastSeasonHandler dbConn user
    :<|> seasonScheduleHandler dbConn user
    :<|> storeServer dbConn user
    :<|> gameFrameHandler dbConn user
    :<|> teamPageHandler dbConn user
    :<|> saveTeamHandler dbConn user
    :<|> startNewSeasonHandler dbConn
    :<|> playRoundHandler dbConn user
    :<|> gameViewHandler dbConn user
protectedServer _ _ = throwAll toLogin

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
server :: Connection -> SAS.CookieSettings -> SAS.JWTSettings -> Server API
server dbConn cookieSettings jwtSettings =
  publicServer dbConn cookieSettings jwtSettings
    :<|> protectedServer dbConn

-- Create the application with a database connection
-- Note: The context will be set up in Main.hs
app :: Context '[SAS.CookieSettings, SAS.JWTSettings] -> Connection -> Application
app ctx@(cookieSettings :. jwtSettings :. EmptyContext) dbConn =
  serveWithContext (Proxy :: Proxy API) ctx (server dbConn cookieSettings jwtSettings)
