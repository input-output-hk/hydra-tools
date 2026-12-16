{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

module Lib.GitHub.WebHookServer
  ( PushHookAPI,
    IssueCommentHookAPI,
    PullRequestHookAPI,
    CheckSuiteHookAPI,
    SingleHookEndpointAPI,
    HealthEndpointAPI,
    BridgeAPI,
    GitHubKey (..),
    gitHubKey,
    logRejectedHooks,
  )
where

import Control.Monad (guard, when)
import Data.Aeson (encode, object, (.=))
import Data.ByteString.Char8 (ByteString)
import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isAlphaNum, isAscii)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeLatin1)
import GitHub.Data.Webhooks.Events
  ( CheckRunEvent,
    CheckSuiteEvent,
    EventHasRepo (repoForEvent),
    IssueCommentEvent,
    PullRequestEvent,
    PushEvent,
  )
import GitHub.Data.Webhooks.Payload (whRepoFullName)
import Network.HTTP.Types (status401)
import Network.Wai (Application, pathInfo, requestHeaders, responseStatus)
import Servant (Context (..), Get, HasContextEntry (..), JSON, Post, (:<|>), (:>))
import Servant.GitHub.Webhook (GitHubEvent, GitHubSignedReqBody, RepoWebhookEvent (..))
import qualified Servant.GitHub.Webhook as GitHub

-- Push Hook
type PushHookAPI =
  GitHubEvent '[ 'WebhookPushEvent]
    :> GitHubSignedReqBody '[JSON] PushEvent
    :> Post '[JSON] ()

-- Issue Comment Hook
type IssueCommentHookAPI =
  GitHubEvent '[ 'WebhookIssueCommentEvent]
    :> GitHubSignedReqBody '[JSON] IssueCommentEvent
    :> Post '[JSON] ()

-- PullRequest Hook
type PullRequestHookAPI =
  GitHubEvent '[ 'WebhookPullRequestEvent]
    :> GitHubSignedReqBody '[JSON] PullRequestEvent
    :> Post '[JSON] ()

-- Check Suite Hook
type CheckSuiteHookAPI =
  GitHubEvent '[ 'WebhookCheckSuiteEvent]
    :> GitHubSignedReqBody '[JSON] CheckSuiteEvent
    :> Post '[JSON] ()

-- Check Run Hook
type CheckRunHookAPI =
  GitHubEvent '[ 'WebhookCheckRunEvent]
    :> GitHubSignedReqBody '[JSON] CheckRunEvent
    :> Post '[JSON] ()

type SingleHookEndpointAPI =
  "hook"
    :> ( PushHookAPI
           :<|> IssueCommentHookAPI
           :<|> PullRequestHookAPI
           :<|> CheckSuiteHookAPI
           :<|> CheckRunHookAPI
       )

type HealthEndpointAPI = "health" :> Get '[JSON] (Maybe Text)

type BridgeAPI = SingleHookEndpointAPI :<|> HealthEndpointAPI

newtype GitHubKey = GitHubKey (forall result. GitHub.GitHubKey result)

gitHubKey :: ByteString -> GitHubKey
gitHubKey k = GitHubKey $ GitHub.gitHubKey (pure k)

-- Servant has already decoded the event here, but has yet to check its signature.
instance (EventHasRepo result) => HasContextEntry '[GitHubKey, Text -> IO ()] (GitHub.GitHubKey result) where
  getContextEntry (GitHubKey key :. remember :. _) =
    GitHub.GitHubKey $ \idx event -> do
      remember $! whRepoFullName (repoForEvent event)
      GitHub.unGitHubKey key idx event

logRejectedHooks :: ((Text -> IO ()) -> Application) -> Application
logRejectedHooks serve req respond = do
  claimedRepo <- newIORef Nothing
  serve (writeIORef claimedRepo . Just) req $ \res -> do
    result <- respond res
    when (responseStatus res == status401 && pathInfo req == ["hook"]) $ do
      repo <- readIORef claimedRepo
      BS.putStrLn . LBS.toStrict . encode $
        object
          [ "message" .= ("github_webhook_401" :: Text),
            "claimed_repository" .= (repo >>= repository),
            "hook_id" .= header "X-GitHub-Hook-ID",
            "delivery" .= header "X-GitHub-Delivery",
            "event" .= header "X-GitHub-Event",
            "target_id" .= header "X-GitHub-Hook-Installation-Target-ID",
            "target_type" .= header "X-GitHub-Hook-Installation-Target-Type"
          ]
    pure result
  where
    header name = do
      value <- decodeLatin1 <$> lookup name (requestHeaders req)
      guard (identifier value)
      pure value
    repository name = do
      [owner, project] <- pure (T.splitOn "/" name)
      guard (identifier owner && identifier project)
      pure name
    identifier t =
      T.length t >= 1
        && T.length t <= 100
        && T.all (\c -> isAscii c && (isAlphaNum c || c `elem` ("._-" :: String))) t
