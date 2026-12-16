{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Main where

import Control.Concurrent.Async as Async
import Data.ByteString.Char8 qualified as C8
import Data.IORef (newIORef)
import Data.Maybe (fromMaybe)
import Data.String.Conversions (cs)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (secondsToNominalDiffTime)
import Database.PostgreSQL.Simple
import Lib.Bridge.GitHubToHydra
  ( GitHubToHydraEnv (..),
    app,
    hydraClient,
    hydraClientEnv,
    parseInstallIds,
    runApp,
  )
import Lib.Bridge.HydraToGitHub
  ( HydraToGitHubEnv (..),
    fetchGitHubTokens,
    notificationWatcher,
    runHydraToGitHubT,
    statusHandlers,
  )
import Lib.Bridge.Watchdog (WatchdogEnv (..), mkWatchdogEnv, watchdog)
import Lib.GitHub (gitHubKey)
import Lib.Hydra (HydraClientEnv (..))
import System.Environment (getEnv, lookupEnv)
import System.Exit (die)
import System.IO (BufferMode (..), hSetBuffering, stderr, stdin, stdout)

getGhAppInstallIds :: IO [(Text, Int)]
getGhAppInstallIds = do
  ghAppInstallIds <- parseInstallIds . Text.pack <$> getEnv "GITHUB_APP_INSTALL_IDS"
  either
    (die . ("Failed to parse " <>))
    pure
    ghAppInstallIds

main :: IO ()
main = do
  hSetBuffering stdin LineBuffering
  hSetBuffering stdout LineBuffering
  hSetBuffering stderr LineBuffering

  -- Read environment variables
  host <- fromMaybe "localhost" <$> lookupEnv "HYDRA_HOST"
  db <- fromMaybe "localhost" <$> lookupEnv "HYDRA_DB"
  db_user <- fromMaybe mempty <$> lookupEnv "HYDRA_DB_USER"
  db_pass <- fromMaybe mempty <$> lookupEnv "HYDRA_DB_PASS"
  api_user <- maybe mempty Text.pack <$> lookupEnv "HYDRA_USER"
  api_pass <- maybe mempty Text.pack <$> lookupEnv "HYDRA_PASS"
  port <- maybe 8080 read <$> lookupEnv "PORT"
  stateDir <- getEnv "HYDRA_STATE_DIR"
  hydraKeepEvals <- maybe 2 read <$> lookupEnv "HYDRA_KEEP_EVALS"

  ghEndpointUrl <- maybe "https://api.github.com" cs <$> lookupEnv "GITHUB_ENDPOINT_URL"
  ghUserAgent <- maybe "hydra-github-bridge" cs <$> lookupEnv "GITHUB_USER_AGENT"
  ghKey <- maybe mempty C8.pack <$> lookupEnv "GITHUB_WEBHOOK_SECRET"
  ghAppId <- read <$> getEnv "GITHUB_APP_ID"
  ghAppKeyFile <- getEnv "GITHUB_APP_KEY_FILE"

  -- Authenticate to GitHub
  ghAppInstallIds <- getGhAppInstallIds

  ghTokens <- fetchGitHubTokens ghAppId ghAppKeyFile ghEndpointUrl ghUserAgent ghAppInstallIds
  ghTokensRef <- newIORef ghTokens

  putStrLn $ "Connecting to Hydra at " <> host
  env <- hydraClientEnv (Text.pack host) api_user api_pass

  putStrLn $ "Server is starting on port " ++ show port

  -- Start the app loop
  let numWorkers = 10 -- default number of workers
      hydraToGitHubEnv =
        HydraToGitHubEnv
          { htgEnvHydraHost = host,
            htgEnvHydraStateDir = stateDir,
            htgEnvGhAppId = ghAppId,
            htgEnvGhAppKeyFile = ghAppKeyFile,
            htgEnvGhEndpointUrl = ghEndpointUrl,
            htgEnvGhUserAgent = ghUserAgent,
            htgEnvGhAppInstallIds = ghAppInstallIds,
            htgEnvGhTokens = ghTokensRef
          }

      gitHubToHydraEnv =
        GitHubToHydraEnv
          { gthEnvHydraClient = hceClientEnv env,
            gthEnvGitHubKey = gitHubKey ghKey,
            gthEnvGhAppInstallIds = ghAppInstallIds,
            gthEnvKeepEvals = hydraKeepEvals
          }

      watchdogInterval = secondsToNominalDiffTime 60
      idleThreshold = secondsToNominalDiffTime 120
  watchdogEnv <- mkWatchdogEnv watchdogInterval idleThreshold port

  let heartbeats = watchdogEnv.watchdogHeartbeats

  let withBridgeDb = withConnect (ConnectInfo db 5432 db_user db_pass "hydra")
      statusWorker = withBridgeDb (runHydraToGitHubT hydraToGitHubEnv . statusHandlers heartbeats)
  supervise $
    [ ("watchdog", withBridgeDb (watchdog watchdogEnv)),
      ("Hydra client", withBridgeDb (hydraClient heartbeats env)),
      ("notification watcher", withBridgeDb (runHydraToGitHubT hydraToGitHubEnv . notificationWatcher heartbeats)),
      ("web server", withBridgeDb (runApp heartbeats port . app gitHubToHydraEnv))
    ]
      ++ replicate numWorkers ("status handler", statusWorker)

-- All these workers live for the lifetime of the process. Let main exit on the
-- first completion, without waiting for blocked siblings to acknowledge cancellation.
supervise :: [(String, IO ())] -> IO ()
supervise workers = do
  threads <- mapM (\(name, action) -> Async.async (action >> pure name)) workers
  (_, name) <- Async.waitAny threads
  die (name <> " returned unexpectedly")
