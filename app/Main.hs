{-# LANGUAGE OverloadedStrings #-}

module Main where

import qualified API.Routes as App
import Crypto.JOSE.JWK (KeyMaterialGenParam (RSAGenParam), genJWK)
import Database.SQLite.Simple (open)
import Network.Wai.Handler.Warp (run)
import Servant (Context (..))
import Servant.Auth.Server as SAS
import System.Environment (lookupEnv)
import System.Exit (die)
import User.DevReset (resetDevData)
import User.Seed (rerollPool)

main :: IO ()
main = do
  -- Initialize database connection
  putStrLn "=== Initializing Baseball Game ==="
  dbConn <- open "app.db"
  putStrLn "Database connected!"
  -- Schema and the player roster are provisioned by the SQL migrations
  -- (run `cabal run util -- db-init app.db`), not seeded here.
  -- Unset means development; an unknown value stops here rather than wiping data.
  env <- lookupEnv "WAXBALL_ENV"
  let devReset = do
        resetDevData dbConn
        putStrLn "Dev reset: cards rerolled, teams cleared, bot teams drafted, seasons kept!"
  case env of
    Just "production" -> do
      rerollPool dbConn
      putStrLn "Production: pool rerolled, keeping collections, teams and accounts."
    Just "development" -> devReset
    Nothing -> devReset
    Just other -> die ("Unknown WAXBALL_ENV " ++ show other ++ ": use production or development.")

  -- Generate JWT key for authentication
  jwk <- genJWK (RSAGenParam 256)
  putStrLn "JWT key generated!"

  -- Configure JWT and Cookie settings
  let jwtCfg = defaultJWTSettings jwk
      cookieCfg =
        defaultCookieSettings
          { cookieIsSecure = NotSecure, -- For development
            cookieXsrfSetting = Nothing -- Disable XSRF protection for testing
          }
      ctx = cookieCfg :. jwtCfg :. EmptyContext
  putStrLn "Authentication context configured!"

  -- Start web server with database connection
  let port = 8080
  putStrLn $ "Starting server on port " ++ show port
  putStrLn "Visit http://localhost:8080 to login"
  run port (App.app ctx dbConn)
