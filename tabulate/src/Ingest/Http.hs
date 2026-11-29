{-# LANGUAGE OverloadedStrings #-}
-- | Fetch a URL (or read a local file) as UTF-8 text.
module Ingest.Http (fetchText) where

import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import Data.List (isPrefixOf)
import Network.HTTP.Client
import Network.HTTP.Client.TLS (newTlsManager)
import Network.HTTP.Types.Header (hUserAgent)

-- | An http(s) URL is fetched; anything else (optionally prefixed "file://") is read from disk.
-- Reading from disk lets a parser be compared against a saved page.
fetchText :: String -> IO String
fetchText src
  | "http://" `isPrefixOf` src || "https://" `isPrefixOf` src = do
      mgr <- newTlsManager
      req <- parseRequest src
      let req' = req { requestHeaders = [(hUserAgent, "Mozilla/5.0")], responseTimeout = responseTimeoutMicro 120000000 }
      resp <- httpLbs req' mgr
      pure (decode (responseBody resp))
  | otherwise = do
      bytes <- BL.readFile (if "file://" `isPrefixOf` src then drop 7 src else src)
      pure (decode bytes)
  where
    decode = T.unpack . TE.decodeUtf8With TE.lenientDecode . BL.toStrict
