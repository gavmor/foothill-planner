{-# LANGUAGE OverloadedStrings #-}
-- | Foothill's Transfer Equivalency System (TES) public view: which courses at another college Foothill
-- lists as equivalent to Foothill courses. Reference data only; Foothill's Evaluations Office makes the
-- official decision. TES uses legacy Foothill course numbers (e.g. ENGL 1A), not today's (ENGL C1000).
module Tes
  ( TesFile (..)
  , Equivalency (..)
  , TesCourse (..)
  , loadTes
  , writeTes
  , lookupTransfer
  , transferKey
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), eitherDecodeFileStrict, encode, object, withObject, (.:), (.:?), (.=))
import qualified Data.ByteString.Lazy as BL

data TesCourse = TesCourse
  { tcSubject :: String
  , tcNumber  :: String
  , tcTitle   :: String
  , tcCredits :: Double
  } deriving (Show, Eq)

-- | One TES row: the transfer course(s) and the Foothill course(s) they are equivalent to.
data Equivalency = Equivalency
  { eqTransfer :: [TesCourse]
  , eqFoothill :: [TesCourse]
  , eqBegin    :: Maybe String   -- ISO date, when the row states one
  , eqEnd      :: Maybe String
  } deriving (Show, Eq)

data TesFile = TesFile
  { tfSending      :: String     -- the college whose courses are being matched
  , tfReceiving    :: String
  , tfSourceUrl    :: String
  , tfSaved        :: String     -- when the page was saved
  , tfEquivalencies :: [Equivalency]
  } deriving (Show, Eq)

instance ToJSON TesCourse where
  toJSON c = object ["code" .= unwords [tcSubject c, tcNumber c], "title" .= tcTitle c, "credits" .= tcCredits c]

-- | "KRESGE COLLEGE 80A" -> subject "KRESGE COLLEGE", number "80A" (the number is the last word).
instance FromJSON TesCourse where
  parseJSON = withObject "course" $ \o -> do
    code <- o .: "code"
    case reverse (words code) of
      num : subj@(_ : _) -> TesCourse (unwords (reverse subj)) num <$> o .: "title" <*> o .: "credits"
      _ -> fail ("course code needs a subject and a number: " ++ show (code :: String))

instance ToJSON Equivalency where
  toJSON e = object (["transfer" .= eqTransfer e, "foothill" .= eqFoothill e]
                     ++ maybe [] (\d -> ["begin" .= d]) (eqBegin e) ++ maybe [] (\d -> ["end" .= d]) (eqEnd e))

instance FromJSON Equivalency where
  parseJSON = withObject "equivalency" $ \o -> Equivalency <$> o .: "transfer" <*> o .: "foothill" <*> o .:? "begin" <*> o .:? "end"

instance ToJSON TesFile where
  toJSON t = object
    [ "sending" .= tfSending t, "receiving" .= tfReceiving t, "source_url" .= tfSourceUrl t
    , "saved" .= tfSaved t, "equivalencies" .= tfEquivalencies t ]

instance FromJSON TesFile where
  parseJSON = withObject "tes" $ \o ->
    TesFile <$> o .: "sending" <*> o .: "receiving" <*> o .: "source_url" <*> o .: "saved" <*> o .: "equivalencies"

loadTes :: FilePath -> IO TesFile
loadTes f = eitherDecodeFileStrict f >>= either (\e -> fail (f ++ ": " ++ e)) pure

-- | Valid JSON laid out one equivalency per line, so the file stays short and diffs row by row.
writeTes :: FilePath -> TesFile -> IO ()
writeTes f t = BL.writeFile f (BL.intercalate "\n" (
  [ "{"
  , "\"sending\": " <> encode (tfSending t) <> ","
  , "\"receiving\": " <> encode (tfReceiving t) <> ","
  , "\"source_url\": " <> encode (tfSourceUrl t) <> ","
  , "\"saved\": " <> encode (tfSaved t) <> ","
  , "\"equivalencies\": [" ]
  ++ [ encode e <> (if i < n then "," else "") | (i, e) <- zip [1 :: Int ..] (tfEquivalencies t) ]
  ++ [ "]", "}", "" ]))
  where n = length (tfEquivalencies t)

-- | "KRESGE COLLEGE 80A": the sending-college course as TES prints it (subject, space, number).
transferKey :: TesCourse -> String
transferKey c = tcSubject c ++ " " ++ tcNumber c

-- | Rows whose transfer side includes the course with that key.
lookupTransfer :: TesFile -> String -> [Equivalency]
lookupTransfer t key = [e | e <- tfEquivalencies t, any ((== key) . transferKey) (eqTransfer e)]
