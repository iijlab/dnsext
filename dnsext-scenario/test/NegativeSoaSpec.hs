{-# LANGUAGE OverloadedStrings #-}

-- | Whether a negative answer from the cache carries the SOA of the zone,
--   like the first one does (RFC 2308 Sec 6).  For iijlab/dnsext#363.
--
--   The SOA TTL and MINIMUM are 60 seconds.  Each name is asked at 0, 5
--   and 15 seconds, so the second and third answers come from the cache.
--   "negative-soa-insecure" is the same world with validation disabled
--   from the root down.
module NegativeSoaSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Exception (throwIO)
import Control.Monad (forM_)
import DNS.Do53.Client hiding (lookup)
import DNS.Do53.Internal
import DNS.Types hiding (Answer)
import Data.String (fromString)
import Test.Hspec

import Harness

spec :: Spec
spec = forM_ ["negative-soa", "negative-soa-insecure"] $ \name ->
    aroundAll (withScenario name) $
        describe ("a negative answer from the cache in " ++ name) $
            forM_ [("do0", FlagClear), ("do1", FlagSet)] $ \(tag, dob) ->
                forM_ [("nx-", NXDomain), ("nd-", NoErr)] $ \(pre, rc) -> do
                    let dom = fromString (pre ++ tag ++ ".example.")
                    it ("has the SOA: " ++ show dom ++ " A") $ \sc -> do
                        rs <- mapM (\d -> threadDelay d >> askDO sc dob dom) [0, 5000000, 10000000]
                        forM_ rs $ \m -> do
                            rcode m `shouldBe` rc
                            -- One SOA, with no more than the 60 seconds the zone gave.
                            [rrttl rr | rr <- authority m, rrtype rr == SOA]
                                `shouldSatisfy` \ts -> length ts == 1 && all (<= 60) ts

-- | Asks the resolver with RD set and DO as given.
askDO :: Scenario -> FlagOp -> Domain -> IO DNSMessage
askDO sc dob dom = do
    let ri =
            defaultResolveInfo
                { rinfoIP = "127.0.0.1"
                , rinfoPort = scenarioResolver sc
                , rinfoActions = defaultResolveActions{ractionTimeoutTime = 3000000}
                }
    er <- udpTcpResolver ri (Question dom A IN) (rdFlag FlagSet <> doFlag dob)
    either throwIO (pure . replyDNSMessage) er
