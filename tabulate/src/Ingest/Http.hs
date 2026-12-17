{-# LANGUAGE OverloadedStrings #-}
-- | Fetch a URL (or read a local file) as UTF-8 text.
module Ingest.Http (fetchText, fetchPage, Limits (..), patient, failureReason) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TE
import Control.Exception (SomeException, fromException)
import Control.Monad (unless, when)
import Data.List (isPrefixOf)
import Network.HTTP.Client
import Network.HTTP.Client.TLS (newTlsManager)
import Network.HTTP.Types.Header (hUserAgent)
import Network.HTTP.Types.Status (statusCode, statusIsSuccessful)

-- | How long a fetch may take and how much it may bring back. A fetch made while a person waits for an
-- answer needs both small; one made from a terminal does not.
data Limits = Limits
  { limSeconds :: Int   -- ^ for the response to start arriving
  , limBytes   :: Int   -- ^ of body, after decompression; a longer body is an error, not a truncation
  }

-- | The limits of an ingest run by hand: two minutes and 64 MiB.
patient :: Limits
patient = Limits 120 (64 * 1024 * 1024)

-- | An http(s) URL is fetched; anything else (optionally prefixed "file://") is read from disk.
-- Reading from disk lets a parser be compared against a saved page.
fetchText :: String -> IO String
fetchText = fmap T.unpack . fetchPage patient

-- | 'fetchText' within stated limits, as 'T.Text': a schedule page is megabytes, and as a 'String' it
-- is forty times that.
fetchPage :: Limits -> String -> IO T.Text
fetchPage limits src
  | "http://" `isPrefixOf` src || "https://" `isPrefixOf` src = do
      mgr <- newTlsManager
      req <- parseRequest src
      let req' = req { requestHeaders = [(hUserAgent, "Mozilla/5.0")]
                     , responseTimeout = responseTimeoutMicro (limSeconds limits * 1000000) }
      withResponse req' mgr $ \resp -> do
        -- a refusal is an error here, not a page to be parsed and found empty
        unless (statusIsSuccessful (responseStatus resp)) $
          fail ("the server answered " ++ show (statusCode (responseStatus resp)))
        chunks <- brConsumeUpTo (limBytes limits) (responseBody resp)
        pure (decode (B.concat chunks))
  | otherwise = decode . BL.toStrict <$> BL.readFile (if "file://" `isPrefixOf` src then drop 7 src else src)
  where
    decode = TE.decodeUtf8With TE.lenientDecode

-- | Why a fetch failed, in a few words: the kind of failure, without the request that made it.
failureReason :: SomeException -> String
failureReason e = case fromException e of
  Just (HttpExceptionRequest _ content) -> unwords (take 1 (words (show content)))
  Just (InvalidUrlException _ why) -> why
  Nothing -> case fromException e of
    Just io -> unwords (words (ioeText (io :: IOError)))
    Nothing -> unwords (words (take 120 (show e)))
  where
    -- "user error (the server answered 403)" -> "the server answered 403"
    ioeText io = let s = show io in maybe s (takeWhile (/= ')')) (afterPrefix "user error (" s)
    afterPrefix p s = if p `isPrefixOf` s then Just (drop (length p) s) else Nothing

-- | The whole body, or an error once it passes the limit.
brConsumeUpTo :: Int -> BodyReader -> IO [B.ByteString]
brConsumeUpTo limit reader = go 0 []
  where
    go seen acc = do
      chunk <- brRead reader
      if B.null chunk then pure (reverse acc) else do
        let seen' = seen + B.length chunk
        when (seen' > limit) (fail ("the page is longer than " ++ show limit ++ " bytes"))
        go seen' (chunk : acc)
