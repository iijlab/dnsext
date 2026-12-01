{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}

module DNS.DoX.HTTP3 where

import qualified Control.Exception as E
import DNS.Do53.Internal
import qualified Network.HTTP3.Client as H3

import DNS.DoX.GiveUp
import DNS.DoX.HTTP2
import DNS.DoX.Imports
import DNS.DoX.QUIC

http3PersistentResolver :: PersistentResolver
http3PersistentResolver ri@ResolveInfo{..} body = do
    cc <- getQUICParams ri tag "h3" -- TLS SNI
    toDNSError "http3PersistentResolver" $ runQUICUntil ri cc $ \gu conn -> do
        E.bracket H3.allocSimpleConfig H3.freeSimpleConfig $ \conf -> do
            orTimeoutExpired
                =<< H3.runWith conn cliconf conf (onceUp gu $ doHTTP tag ri body) (giveUpSTM gu)
            saveResumptionInfo conn ri tag
  where
    tag = nameTag ri "H3"
    auth = fromMaybe (show rinfoIP) rinfoServerName
    cliconf =
        H3.defaultClientConfig
            { H3.scheme = "https"
            , H3.authority = auth -- HTTP :authority
            }

http3Resolver :: OneshotResolver
http3Resolver ri@ResolveInfo{..} q qctl = do
    cc <- getQUICParams ri tag "h3" -- TLS SNI
    toDNSError "http3Resolver" $ runQUICUntil ri cc $ \gu conn -> do
        E.bracket H3.allocSimpleConfig H3.freeSimpleConfig $ \conf -> do
            res <-
                orTimeoutExpired
                    =<< H3.runWith conn cliconf conf (onceUp gu $ doHTTPOneshot tag ri q qctl) (giveUpSTM gu)
            saveResumptionInfo conn ri tag
            return res
  where
    tag = nameTag ri "H3"
    auth = fromMaybe (show rinfoIP) rinfoServerName
    cliconf =
        H3.defaultClientConfig
            { H3.scheme = "https"
            , H3.authority = auth -- HTTP :authority
            }
