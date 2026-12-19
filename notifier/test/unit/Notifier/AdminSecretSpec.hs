-- | The admin secret's rotation window.
module Notifier.AdminSecretSpec (spec) where

import Notifier.AdminSecret (AdminCheck (..), checkAdminSecret)
import Test.Hspec

spec :: Spec
spec = describe "checkAdminSecret" $ do
  it "says when no secret is configured, whatever is presented" $ do
    checkAdminSecret Nothing Nothing Nothing `shouldBe` AdminNotConfigured
    checkAdminSecret Nothing (Just "old") (Just "old") `shouldBe` AdminNotConfigured
  it "accepts the current secret" $
    checkAdminSecret (Just "new") Nothing (Just "new") `shouldBe` AdminAccepted
  it "accepts the previous secret only while it is configured" $ do
    checkAdminSecret (Just "new") (Just "old") (Just "old") `shouldBe` AdminAccepted
    checkAdminSecret (Just "new") Nothing (Just "old") `shouldBe` AdminRefused
  it "still accepts the current secret during the window" $
    checkAdminSecret (Just "new") (Just "old") (Just "new") `shouldBe` AdminAccepted
  it "refuses another value, a prefix, or no header" $ do
    checkAdminSecret (Just "new") (Just "old") (Just "other") `shouldBe` AdminRefused
    checkAdminSecret (Just "new") (Just "old") (Just "ne") `shouldBe` AdminRefused
    checkAdminSecret (Just "new") (Just "old") Nothing `shouldBe` AdminRefused
  it "never matches an empty secret" $ do
    checkAdminSecret (Just "new") (Just "") (Just "") `shouldBe` AdminRefused
    checkAdminSecret (Just "") Nothing (Just "") `shouldBe` AdminRefused
