module DNS.Do53.System (
    getDefaultDnsServers,
)
where

import DNS.Do53.Imports

import Data.Char (isSpace)

getDefaultDnsServers :: FilePath -> IO [String]
getDefaultDnsServers file = toAddresses <$> readFile file
  where
    toAddresses :: String -> [String]
    toAddresses cs = map extract (filter ("nameserver" `isPrefixOf`) (lines cs))
    extract = takeWhile (not . isEnd) . dropWhile isSpace . drop 11
    isEnd = or . sequence [isSpace, (==) '#', (==) ';']
