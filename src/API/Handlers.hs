{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module API.Handlers where

import Control.Applicative ((<|>))
import Control.Monad.IO.Class (liftIO)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy.Char8 as L8
import Data.List (find)
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Text as T
import Database.SQLite.Simple (Connection)
import Servant
import Servant.Auth.Server as SAS
import Text.Blaze.Html5 as H
import Text.Read (readMaybe)
import User.Auth (LoginCredentials (..), RegisterData (..), authenticateUser, createUser, fetchUserCardViews, validateRegistration)
import User.AuthenticatedUser (AuthenticatedUser (..))
import User.Collection (maxCollection, ownedPlayerIds)
import User.SeasonStore (currentSeasonId, loadCurrentSeason, loadGameState, loadSeasonById, pastSeasons, saveRound, startSeason)
import User.Team (fetchLeagueTeams, loadTeam, saveTeam, validateLineup)
import View.Auth (loginErrorHtml, loginFailedHtml, loginPageHtml, loginSuccessRedirectHtml, logoutHtml, registrationErrorHtml, registrationFailedHtml, registrationSuccessHtml)
import View.Game (Replay (..), gameViewerHtml)
import View.PastSeasons (pastSeasonsPageToHtml)
import View.PersonalCollection (personalCollectionPageToHtml)
import View.Season (pastSeasonPageToHtml, scheduleFragment, seasonPageToHtml)
import View.Team (teamPageToHtml)
import View.User (dashboardFragment, userPageToHtml)
import WaxBall.Game (GameState (..))
import WaxBall.Season (GameResult (..), LeagueTeam (..), SeasonState (..), emptySeason, hasStarted, isSeasonComplete, runPlayRound)

loginPageHandler :: Handler Html
loginPageHandler = return loginPageHtml

-- Login handler - processes login form
loginHandler :: Connection -> SAS.CookieSettings -> SAS.JWTSettings -> [(String, String)] -> Handler (Headers '[Header "Set-Cookie" SAS.SetCookie, Header "HX-Redirect" String] Html)
loginHandler dbConn cookieSettings jwtSettings formData = do
  let getFormValue key = T.pack <$> lookup key formData
      username = getFormValue "username"
      password = getFormValue "password"
  case (username, password) of
    (Just u, Just p) -> do
      let creds = LoginCredentials u p
      maybeUser <- liftIO $ authenticateUser dbConn creds
      case maybeUser of
        Just user -> do
          maybeSessionCookie <- liftIO $ SAS.makeSessionCookie cookieSettings jwtSettings user
          case maybeSessionCookie of
            Just sCookie ->
              -- HTMX reads the HX-Redirect response header and navigates client-side,
              -- so no inline <script> redirect is needed.
              return $ addHeader sCookie $ addHeader "/user" loginSuccessRedirectHtml
            Nothing -> throwError err500 {errBody = L8.pack "Failed to create authentication cookie"}
        Nothing -> return $ noHeader $ noHeader loginFailedHtml
    _ -> return $ noHeader $ noHeader loginErrorHtml

-- Register handler - processes registration form
registerHandler :: Connection -> [(String, String)] -> Handler Html
registerHandler dbConn formData = do
  let getFormValue key = T.pack <$> lookup key formData
      username = getFormValue "username"
      email = getFormValue "email"
      password = getFormValue "password"
  case (username, email, password) of
    (Just u, Just e, Just p) -> do
      let regData = RegisterData u e p
      validation <- liftIO $ validateRegistration dbConn regData
      case validation of
        Left errorMsg -> return $ registrationFailedHtml errorMsg
        Right () -> do
          result <- liftIO $ createUser dbConn regData
          case result of
            Left errorMsg -> return $ registrationFailedHtml errorMsg
            Right _ -> return registrationSuccessHtml
    _ -> return registrationErrorHtml

-- Logout handler - clears user session
logoutHandler :: Handler Html
logoutHandler = return logoutHtml

-- User page handler - status strip over the game shell
userPageHandler :: Connection -> AuthenticatedUser -> Handler Html
userPageHandler dbConn user = do
  loaded <- liftIO $ loadCurrentSeason dbConn
  cardViews <- liftIO $ fetchUserCardViews dbConn (auId user)
  team <- liftIO $ loadTeam dbConn (auId user)
  return $ userPageToHtml user (length cardViews) maxCollection (isJust team) (maybe emptySeason snd loaded)

personalCollectionPageHandler :: Connection -> AuthenticatedUser -> Handler Html
personalCollectionPageHandler dbConn user =
  personalCollectionPageToHtml user maxCollection <$> liftIO (fetchUserCardViews dbConn (auId user))

-- Season page handler
seasonPageHandler :: Connection -> AuthenticatedUser -> Handler Html
seasonPageHandler dbConn user = do
  loaded <- liftIO $ loadCurrentSeason dbConn
  return $ seasonPageToHtml user (fst <$> loaded) (maybe emptySeason snd loaded)

-- The dashboard's #game-shell: the next round and recent games to replay.
gameFrameHandler :: Connection -> AuthenticatedUser -> Handler Html
gameFrameHandler dbConn user = do
  loaded <- liftIO $ loadCurrentSeason dbConn
  return $ dashboardFragment (auId user) (fst <$> loaded) (maybe emptySeason snd loaded)

-- Start a league season with every account that has a valid saved team.
startNewSeasonHandler :: Connection -> Handler Html
startNewSeasonHandler dbConn = do
  teams <- liftIO $ fetchLeagueTeams dbConn
  loaded <- liftIO $ loadCurrentSeason dbConn
  case loaded of
    Just (_, s) | hasStarted s && not (isSeasonComplete s) -> throwError err400 {errBody = L8.pack "Finish the current season before starting a new one."}
    _ | length teams < 2 -> throwError err400 {errBody = L8.pack "The league needs at least two accounts with a saved team."}
    _ -> do
      liftIO $ startSeason dbConn [(teamId t, teamName t) | t <- teams]
      redirectTo "/user"

-- Simulate every game in the current round with the teams as saved right now,
-- then Post-Redirect-Get to /user, where the results can be replayed.
playRoundHandler :: Connection -> AuthenticatedUser -> Handler Html
playRoundHandler dbConn user = do
  loaded <- liftIO $ loadCurrentSeason dbConn
  case loaded of
    Just (seasonId, seasonState)
      | auId user `elem` [tid | (tid, _) <- leagueTeams seasonState] -> do
          teams <- liftIO $ fetchLeagueTeams dbConn
          played <- liftIO $ runPlayRound teams seasonState
          case played of
            Left msg -> redirectOr "/user" (Left msg)
            Right after -> do
              saved <- liftIO $ saveRound dbConn seasonId seasonState after
              redirectOr "/user" (if saved then Right () else Left "That round was already played.")
    _ -> throwError err403 {errBody = L8.pack "Only teams in this season can play its rounds."}

-- Team page handler - the lineup builder, filled with the saved team.
teamPageHandler :: Connection -> AuthenticatedUser -> Handler Html
teamPageHandler dbConn user = do
  cardViews <- liftIO $ fetchUserCardViews dbConn (auId user)
  saved <- liftIO $ loadTeam dbConn (auId user)
  return $ teamPageToHtml user cardViews saved

-- Save the lineup posted by the team page (9 batters in batting order + a
-- starting pitcher, as the `order` and `pitcher` fields).
saveTeamHandler :: Connection -> AuthenticatedUser -> [(String, String)] -> Handler Html
saveTeamHandler dbConn user formData = do
  owned <- liftIO $ ownedPlayerIds dbConn (auId user)
  let batterIds = maybe [] parseIdList (lookup "order" formData)
      pitcherId = lookup "pitcher" formData >>= readMaybe
  case validateLineup owned batterIds pitcherId of
    Left msg -> throwError err400 {errBody = L8.pack msg}
    Right (bIds, pId) -> do
      liftIO $ saveTeam dbConn (auId user) bIds pId
      redirectTo "/user"

redirectOr :: ByteString -> Either String () -> Handler Html
redirectOr _ (Left msg) = throwError err400 {errBody = L8.pack msg}
redirectOr location (Right ()) = redirectTo location

redirectTo :: ByteString -> Handler Html
redirectTo location = throwError err303 {errHeaders = [("Location", location)]}

-- Parse a comma-separated list of player ids (e.g. "5,3,7"), dropping any blanks
-- or non-numeric pieces.
parseIdList :: String -> [Int]
parseIdList s = [n | piece <- T.splitOn "," (T.pack s), Just n <- [readMaybe (T.unpack piece)]]

pastSeasonsHandler :: Connection -> AuthenticatedUser -> Handler Html
pastSeasonsHandler dbConn user = pastSeasonsPageToHtml user <$> liftIO (pastSeasons dbConn)

pastSeasonHandler :: Connection -> AuthenticatedUser -> Int -> Handler Html
pastSeasonHandler dbConn user seasonId =
  pastSeasonPageToHtml user seasonId <$> loadPastSeason dbConn seasonId

seasonScheduleHandler :: Connection -> AuthenticatedUser -> Int -> Handler Html
seasonScheduleHandler dbConn user seasonId =
  liftIO (loadSeasonById dbConn seasonId) >>= maybe (throwError err404) (return . scheduleFragment (auId user) seasonId)

-- The current season lives on /season.
loadPastSeason :: Connection -> Int -> Handler SeasonState
loadPastSeason dbConn seasonId = do
  current <- liftIO $ currentSeasonId dbConn
  if current == Just seasonId
    then throwError err303 {errHeaders = [("Location", "/season")]}
    else liftIO (loadSeasonById dbConn seasonId) >>= maybe (throwError err404) return

-- Game viewer handler: renders a completed game's board at a given pitch (step)
-- in its log. Without a season it replays from the current season.
gameViewHandler :: Connection -> AuthenticatedUser -> Maybe Int -> Maybe Int -> Maybe Int -> Bool -> Handler Html
gameViewHandler dbConn user maybeSeason maybeGameNum maybeStep fromDashboard = do
  current <- liftIO $ currentSeasonId dbConn
  case maybeSeason <|> current of
    Nothing -> gameFrameHandler dbConn user
    Just sid -> do
      maybeState <- maybe (return Nothing) (liftIO . loadGameState dbConn sid) maybeGameNum
      season <- liftIO $ loadSeasonById dbConn sid
      maybe (back sid) return $ do
        g <- maybeGameNum
        final <- maybeState
        s <- season
        r <- find ((== g) . gameNumber) (gameResults s)
        let nameOf tid = fromMaybe "?" (lookup tid (leagueTeams s))
        -- pitchLog is stored newest-first (cons); reverse for chronological stepping.
        return $
          gameViewerHtml
            (Replay sid g fromDashboard (nameOf (awayTeamId r)) (nameOf (homeTeamId r)))
            (reverse (pitchLog final))
            (fromMaybe 0 maybeStep)
  where
    back sid
      | fromDashboard = gameFrameHandler dbConn user
      | otherwise = seasonScheduleHandler dbConn user sid
