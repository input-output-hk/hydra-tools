{-# LANGUAGE OverloadedStrings #-}

module Lib.Bridge.HydraToGitHubSpec (spec) where

import Control.Exception (evaluate)
import Control.Monad (forM_)
import Database.PostgreSQL.Simple.Notification (Notification (..))
import Lib.Bridge.HydraToGitHub
  ( EmitDecision (..),
    decideEmit,
    hasRequiredKeyword,
    toHydraNotification,
  )
import Lib.GitHub.Client
  ( CheckRunConclusion (..),
  )
import qualified Lib.Hydra as Hydra
import Test.Hspec (Spec, anyErrorCall, describe, it, shouldBe, shouldThrow)

spec :: Spec
spec = do
  describe "evaluation notifications" $ do
    let parse channel payload = toHydraNotification (Notification 1 channel payload)
    it "accepts legacy payloads and both error_changed values" $
      forM_ ["", " 0", " 1"] $ \suffix -> do
        parse "eval_added" ("opaque 42 17" <> suffix) `shouldBe` Hydra.EvalAdded 42 17
        parse "eval_failed" ("opaque 42" <> suffix) `shouldBe` Hydra.EvalFailed 42
    it "rejects invalid flags and extra fields" $ do
      evaluate (parse "eval_added" "opaque 42 17 2") `shouldThrow` anyErrorCall
      evaluate (parse "eval_failed" "opaque 42 0 1") `shouldThrow` anyErrorCall

  describe "hasRequiredKeyword" $ do
    it "matches the bare word as a prefix" $
      hasRequiredKeyword "required" `shouldBe` True
    it "matches as a hyphenated prefix" $
      hasRequiredKeyword "required-aarch64-linux" `shouldBe` True
    it "matches as a hyphenated suffix" $
      hasRequiredKeyword "build-required" `shouldBe` True
    it "matches as a dot-delimited component" $
      hasRequiredKeyword "x86_64-linux.required.foo" `shouldBe` True
    it "matches `nonrequired` as a prefix" $
      hasRequiredKeyword "nonrequired" `shouldBe` True
    it "matches `nonrequired` as a dot-delimited component" $
      hasRequiredKeyword "foo.nonrequired.bar" `shouldBe` True
    it "does not match an unrelated job name" $
      hasRequiredKeyword "build" `shouldBe` False
    it "does not match a name that only embeds the substring mid-word" $
      hasRequiredKeyword "foo-not-required-yet" `shouldBe` False

  describe "decideEmit" $ do
    let nonRequiredJob = "x86_64-linux.build"
    let requiredJob = "x86_64-linux.required.build"

    it "emits unconditionally for required-keyword jobs (no status)" $
      decideEmit Nothing requiredJob `shouldBe` Emit
    it "emits unconditionally for required-keyword jobs (Success)" $
      decideEmit (Just Success) requiredJob `shouldBe` Emit
    it "emits for non-required when current conclusion is Failure" $
      decideEmit (Just Failure) nonRequiredJob `shouldBe` Emit
    it "emits for non-required when current conclusion is Cancelled" $
      decideEmit (Just Cancelled) nonRequiredJob `shouldBe` Emit
    it "emits for non-required when current conclusion is TimedOut" $
      decideEmit (Just TimedOut) nonRequiredJob `shouldBe` Emit
    it "emits for non-required when current conclusion is Stale" $
      decideEmit (Just Stale) nonRequiredJob `shouldBe` Emit
    it "defers to prior-failure check for non-required success" $
      decideEmit (Just Success) nonRequiredJob `shouldBe` CheckPriorFailure
    it "defers to prior-failure check for non-required Neutral" $
      decideEmit (Just Neutral) nonRequiredJob `shouldBe` CheckPriorFailure
    it "defers to prior-failure check for non-required with no status" $
      decideEmit Nothing nonRequiredJob `shouldBe` CheckPriorFailure
