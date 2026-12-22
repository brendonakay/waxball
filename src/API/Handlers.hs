{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module API.Handlers where

import Control.Monad.IO.Class (liftIO)
import Control.Monad.State (evalState)
import qualified Data.ByteString.Lazy.Char8 as L8
import Data.IORef (modifyIORef', newIORef, writeIORef)
import Data.List (find, nub)
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Text as T
import Database.SQLite.Simple (Connection)
import Servant
import Servant.Auth.Server as SAS
import System.Random (newStdGen)
import Text.Blaze.Html5 as H
import Text.Read (readMaybe)
import User.Auth (CardView (..), LoginCredentials (..), RegisterData (..), authenticateUser, createUser, fetchOpponentPool, fetchUserCardViews, loadPlayersByIds, loadSeasonTeams, validateRegistration)
import User.AuthenticatedUser (AuthenticatedUser (..))
import View.Auth (loginErrorHtml, loginFailedHtml, loginPageHtml, loginSuccessRedirectHtml, logoutHtml, registrationErrorHtml, registrationFailedHtml, registrationSuccessHtml)
import View.Game (gameViewerHtml)
import View.Games (gamesPageToHtml)
import View.NextGame (nextGamePageToHtml)
import View.PersonalCollection (personalCollectionPageToHtml)
import View.Season (gameFrameSeasonFragment, seasonPageToHtml)
import View.User (userPageToHtml)
import WaxBall.Game (GameState (..), Player)
import WaxBall.Generator.Card (draftLineup)
import WaxBall.Season (GameResult (..), SeasonRef, SeasonState (..), getCurrentSeasonState, newSeasonState, runRecordGameResult, runStartNextGame, setAwayLineup, setHomeLineup)
import WaxBall.State (playGameToCompletion)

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

-- User page handler - user dashboard with game shell
userPageHandler :: Connection -> AuthenticatedUser -> SeasonRef -> Handler Html
userPageHandler dbConn user seasonRef = do
  seasonState <- liftIO $ getCurrentSeasonState seasonRef
  cardViews <- liftIO $ fetchUserCardViews dbConn (auId user)
  return $ userPageToHtml user (length cardViews) seasonState

-- Personal collection page handler - displays user's card collection
personalCollectionPageHandler :: Connection -> AuthenticatedUser -> Handler Html
personalCollectionPageHandler dbConn user = do
  cardViews <- liftIO $ fetchUserCardViews dbConn (auId user)
  return $ personalCollectionPageToHtml user cardViews

-- Season page handler
seasonPageHandler :: AuthenticatedUser -> SeasonRef -> Handler Html
seasonPageHandler user seasonRef = do
  seasonState <- liftIO $ getCurrentSeasonState seasonRef
  return $ seasonPageToHtml user seasonState

-- Games stub page handler
gamesPageHandler :: AuthenticatedUser -> Handler Html
gamesPageHandler user = return $ gamesPageToHtml user

-- Game frame handler - returns HTMX fragment for the landing page game shell.
-- Games are simulated to completion instantly when started, so there is never an
-- in-progress game to show here; always return the season summary fragment
-- (which lists completed games the user can click into for replay).
gameFrameHandler :: AuthenticatedUser -> SeasonRef -> Handler Html
gameFrameHandler _user seasonRef = do
  seasonState <- liftIO $ getCurrentSeasonState seasonRef
  return $ gameFrameSeasonFragment seasonState

-- Start new season handler. Loads the away team + pitchers from the DB roster
-- (the user's picks override the home side at /start-game) and sends the user
-- straight to the card-based lineup selection for game 1, so every game in the
-- season is configured the same way.
startNewSeasonHandler :: Connection -> AuthenticatedUser -> SeasonRef -> Handler Html
startNewSeasonHandler dbConn user seasonRef = do
  (homeTeam, awayTeam, homePitcher, awayPitcher) <- liftIO $ loadSeasonTeams dbConn
  let newSeason = newSeasonState homeTeam awayTeam homePitcher awayPitcher
  liftIO $ writeIORef seasonRef newSeason
  cardViews <- liftIO $ fetchUserCardViews dbConn (auId user)
  return $ nextGamePageToHtml user (currentGameNumber newSeason) cardViews

-- Start current season game handler — applies the lineup the user picked on the
-- next-game page (9 batters in batting order + a starting pitcher, posted as the
-- `order` and `pitcher` fields), simulates the entire game instantly, records the
-- result, and does a Post-Redirect-Get to /user. The completed game appears in
-- the season summary, where the user can click in to replay it.
startSeasonGameHandler :: Connection -> AuthenticatedUser -> SeasonRef -> [(String, String)] -> Handler Html
startSeasonGameHandler dbConn user seasonRef formData = do
  cardViews <- liftIO $ fetchUserCardViews dbConn (auId user)
  let batterIds = maybe [] parseIdList (lookup "order" formData)
      pitcherId = lookup "pitcher" formData >>= readMaybe
  case validateLineup [cvPlayerId cv | cv <- cardViews] batterIds pitcherId of
    Left msg -> throwError err400 {errBody = L8.pack msg}
    Right (bIds, pId) -> do
      (batters, pitcher) <- loadLineup dbConn bIds pId
      liftIO $ modifyIORef' seasonRef (setHomeLineup batters pitcher)
  draftOpponent dbConn user seasonRef
  maybeInitialState <- liftIO $ runStartNextGame seasonRef
  case maybeInitialState of
    Just initialState -> liftIO $ do
      gameRef <- newIORef initialState
      finalState <- playGameToCompletion gameRef
      runRecordGameResult seasonRef finalState
    Nothing -> return () -- Season complete; nothing to start
  throwError err303 {errHeaders = [("Location", "/user")]}

-- Check a posted lineup against the player ids the user owns cards for.
validateLineup :: [Int] -> [Int] -> Maybe Int -> Either String ([Int], Int)
validateLineup _ _ Nothing = Left "Pick a starting pitcher."
validateLineup owned batterIds (Just pitcherId)
  | length batterIds /= 9 = Left "Pick exactly 9 batters."
  | hasDuplicates batterIds = Left "Each batter can only appear once in the lineup."
  | not (all (`elem` owned) batterIds) = Left "Every batter must be in your collection."
  | pitcherId `notElem` owned = Left "The pitcher must be in your collection."
  | otherwise = Right (batterIds, pitcherId)

hasDuplicates :: [Int] -> Bool
hasDuplicates xs = length (nub xs) /= length xs

loadLineup :: Connection -> [Int] -> Int -> Handler ([Player], Player)
loadLineup dbConn batterIds pitcherId = do
  batters <- liftIO $ loadPlayersByIds dbConn batterIds
  pitchers <- liftIO $ loadPlayersByIds dbConn [pitcherId]
  case (length batters == length batterIds, listToMaybe pitchers) of
    (True, Just pitcher) -> return (batters, pitcher)
    _ -> throwError err400 {errBody = L8.pack "Some selected players could not be found."}

-- The away side drafts from the global pool, never from the user's collection.
draftOpponent :: Connection -> AuthenticatedUser -> SeasonRef -> Handler ()
draftOpponent dbConn user seasonRef = do
  (batterIds, pitcherIds) <- liftIO $ fetchOpponentPool dbConn (auId user)
  gen <- liftIO newStdGen
  case evalState (draftLineup batterIds pitcherIds) gen of
    Nothing -> throwError err500 {errBody = L8.pack "Not enough cards in the pool to draft an opponent."}
    Just (bIds, pId) -> do
      (batters, pitcher) <- loadLineup dbConn bIds pId
      liftIO $ modifyIORef' seasonRef (setAwayLineup batters pitcher)

-- Parse a comma-separated list of player ids (e.g. "5,3,7"), dropping any blanks
-- or non-numeric pieces.
parseIdList :: String -> [Int]
parseIdList s = [n | piece <- T.splitOn "," (T.pack s), Just n <- [readMaybe (T.unpack piece)]]

-- Game viewer handler — renders a completed game's board at a given pitch (step)
-- in its log. Prev/Next/jump controls re-request this endpoint with a new step.
gameViewHandler :: AuthenticatedUser -> SeasonRef -> Maybe Int -> Maybe Int -> Handler Html
gameViewHandler _user seasonRef maybeGameNum maybeStep = do
  seasonState <- liftIO $ getCurrentSeasonState seasonRef
  let maybeResult = maybeGameNum >>= \g -> find ((== g) . gameNumber) (gameResults seasonState)
  case maybeResult of
    Nothing -> return $ gameFrameSeasonFragment seasonState
    Just result -> do
      -- pitchLog is stored newest-first (cons); reverse for chronological stepping.
      let chronological = reverse $ pitchLog (gameState result)
          step = fromMaybe 0 maybeStep
      return $ gameViewerHtml (gameNumber result) chronological step

-- Next season game handler — renders the card-based lineup selection page for
-- the upcoming game, populated from the user's personal collection.
nextSeasonGameHandler :: Connection -> AuthenticatedUser -> SeasonRef -> Handler Html
nextSeasonGameHandler dbConn user seasonRef = do
  seasonState <- liftIO $ getCurrentSeasonState seasonRef
  cardViews <- liftIO $ fetchUserCardViews dbConn (auId user)
  return $ nextGamePageToHtml user (currentGameNumber seasonState) cardViews
