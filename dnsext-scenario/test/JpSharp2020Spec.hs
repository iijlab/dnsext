{-# LANGUAGE OverloadedStrings #-}

-- | A delegation with no DS whose server answers from the zone of the
--   parent's apex, as jp.sharp did in 2020.
module JpSharp2020Spec (spec) where

import DNS.Types
import Test.Hspec

import Harness

spec :: Spec
spec = aroundAll (withScenario "jp.sharp-2020") $
    describe "a delegation with no DS whose server holds the parent's apex" $ do
        it "validates what the root vouches for" $ \sc -> do
            a <- ask sc "www.example." A
            answerRcode a `shouldBe` NoErr
            answerAuthentic a `shouldBe` True

        -- Without a DS, the apex of the answering zone is not checked.
        it "answers from the server it was delegated to, unvalidated" $ \sc -> do
            a <- ask sc "host.insecure." A
            answerRcode a `shouldBe` NoErr
            answerAuthentic a `shouldBe` False
            map rdata (answerRRs a) `shouldBe` [rd_a "192.0.2.10"]
