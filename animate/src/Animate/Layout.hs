{-# LANGUAGE OverloadedStrings #-}
-- | The laid-out Sankey that tabulate's @viz OUT.json@ writes. The JSON is the contract between the two
-- packages: geometry is final, so nothing here lays anything out.
module Animate.Layout
  ( Layout (..)
  , Node (..)
  , Link (..)
  , Annotation (..)
  , decodeLayout
  , pathOfLink
  ) where

import Data.Aeson (FromJSON (..), eitherDecode, withObject, (.!=), (.:), (.:?))
import Data.Aeson.Types (Parser)
import qualified Data.ByteString.Lazy as BL
import Data.Text (Text)
import qualified Data.Text as T

data Layout = Layout
  { layoutWidth, layoutHeight :: Double
  , layoutNodes :: [Node]
  , layoutLinks :: [Link]
  , layoutAnnotations :: [Annotation]
  } deriving (Eq, Show)

data Node = Node
  { nodeId, nodeTitle, nodeSub :: Text
  , nodeFlag :: Bool
  , nodeFill :: Text          -- "#rrggbb"
  , nodeLayer :: Int
  , nodeX0, nodeX1, nodeY0, nodeY1 :: Double
  , nodeOpacity :: Double     -- 1 when the file says nothing
  } deriving (Eq, Show)

-- | The centre line runs from (x0, y0) to (x1, y1); stroke it 'linkWidth' wide.
data Link = Link
  { linkSource, linkTarget :: Text
  , linkValue, linkWidth :: Double
  , linkX0, linkY0, linkX1, linkY1 :: Double
  , linkFill :: Text          -- "#rrggbb"
  , linkOpacity :: Double
  } deriving (Eq, Show)

data Annotation
  = AnnText Double Double Text Double Bool Text Text   -- x, y, text, size, bold, fill, anchor
  | AnnRect Double Double Double Double Text Double    -- x, y, w, h, fill, opacity
  deriving (Eq, Show)

instance FromJSON Layout where
  parseJSON = withObject "layout" $ \o ->
    Layout <$> o .: "width" <*> o .: "height" <*> o .: "nodes" <*> o .: "links" <*> o .: "annotations"

instance FromJSON Node where
  parseJSON = withObject "node" $ \o ->
    Node <$> o .: "id" <*> o .: "title" <*> o .: "sub" <*> o .: "flag" <*> o .: "fill" <*> o .: "layer"
         <*> o .: "x0" <*> o .: "x1" <*> o .: "y0" <*> o .: "y1" <*> (o .:? "opacity" .!= 1)

instance FromJSON Link where
  parseJSON = withObject "link" $ \o ->
    Link <$> o .: "source" <*> o .: "target" <*> o .: "value" <*> o .: "width"
         <*> o .: "x0" <*> o .: "y0" <*> o .: "x1" <*> o .: "y1" <*> o .: "fill" <*> o .: "opacity"

instance FromJSON Annotation where
  parseJSON = withObject "annotation" $ \o -> do
    kind <- o .: "kind" :: Parser Text
    case kind of
      "text" -> AnnText <$> o .: "x" <*> o .: "y" <*> o .: "text" <*> o .: "size" <*> o .: "bold" <*> o .: "fill" <*> o .: "anchor"
      "rect" -> AnnRect <$> o .: "x" <*> o .: "y" <*> o .: "w" <*> o .: "h" <*> o .: "fill" <*> o .: "opacity"
      other -> fail ("unknown annotation kind: " ++ T.unpack other)

decodeLayout :: BL.ByteString -> Either String Layout
decodeLayout = eitherDecode

-- | The path node ("P:n") at either end of a link, if there is one. Links between two courses have none.
pathOfLink :: Link -> Maybe Text
pathOfLink l = case filter (T.isPrefixOf "P:") [linkSource l, linkTarget l] of
  p : _ -> Just p
  [] -> Nothing
