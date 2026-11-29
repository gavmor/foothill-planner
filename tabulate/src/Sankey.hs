-- | Sankey diagram layout: a port of the node placement in d3-sankey (Mike Bostock, ISC), restricted to
-- what the planner's path diagrams need. Nodes sit in fixed layers and fixed vertical order; node height
-- is proportional to flow; positions are relaxed toward their neighbours, then collisions are resolved.
--
-- The result is plain geometry; "SankeySvg" draws it.
module Sankey
  ( SNode (..)
  , SLink (..)
  , Params (..)
  , defaultParams
  , PNode (..)
  , PLink (..)
  , Placed (..)
  , layout
  ) where

import Data.Foldable (foldl')
import Data.List (nub, sort, sortOn)
import qualified Data.Map.Strict as M
import qualified Data.Sequence as Seq

data SNode = SNode
  { snId    :: String
  , snLayer :: Int      -- column, left to right (need not be contiguous)
  , snOrder :: Int      -- vertical order within the column, top to bottom
  } deriving (Eq, Show)

data SLink = SLink { slSource :: String, slTarget :: String, slValue :: Double } deriving (Eq, Show)

data Params = Params
  { pExtent      :: (Double, Double, Double, Double)   -- x0, y0, x1, y1
  , pNodeWidth   :: Double
  , pNodePadding :: Double
  , pIterations  :: Int
  } deriving (Eq, Show)

-- | d3-sankey's defaults for width, padding and iterations, in the given extent.
defaultParams :: (Double, Double, Double, Double) -> Params
defaultParams ext = Params ext 15 8 6

data PNode = PNode
  { pnId :: String, pnLayer :: Int, pnValue :: Double
  , pnX0, pnX1, pnY0, pnY1 :: Double
  } deriving (Eq, Show)

-- | A link's centre line runs from (plX0, plY0) at the source to (plX1, plY1) at the target; stroke it
-- 'plWidth' wide.
data PLink = PLink
  { plSource, plTarget :: String
  , plValue, plWidth :: Double
  , plX0, plY0, plX1, plY1 :: Double
  } deriving (Eq, Show)

data Placed = Placed
  { pdNodes :: [PNode]    -- input order
  , pdLinks :: [PLink]    -- input order
  , pdScale :: Double     -- height per unit of flow
  } deriving (Eq, Show)

type Ys = M.Map String (Double, Double)

layout :: Params -> [SNode] -> [SLink] -> Either String Placed
layout ps nodes links
  | null nodes = Left "no nodes"
  | length (nub ids) /= length ids = Left "duplicate node ids"
  | length (nub pairs) /= length pairs = Left "parallel links between the same two nodes"
  | (l : _) <- [l | l <- links, slSource l `notElem` ids || slTarget l `notElem` ids] =
      Left ("link between unknown nodes: " ++ slSource l ++ " -> " ++ slTarget l)
  | otherwise = Right Placed
      { pdNodes = [ PNode (snId n) (snLayer n) (value (snId n)) (x (snId n)) (x (snId n) + nw) (fst (finalYs M.! snId n)) (snd (finalYs M.! snId n)) | n <- nodes ]
      , pdLinks = [ link l | l <- links ]
      , pdScale = ky }
  where
    (ex0, ey0, ex1, ey1) = pExtent ps
    nw = pNodeWidth ps
    py = pNodePadding ps
    ids = map snId nodes
    pairs = [(slSource l, slTarget l) | l <- links]
    layerOf = M.fromList [(snId n, snLayer n) | n <- nodes]
    layers = sort (nub (map snLayer nodes))
    rankOf = M.fromList (zip layers [0 :: Int ..])
    rank n = rankOf M.! (layerOf M.! n)
    columns :: [[String]]
    columns = [ map snId (sortOn snOrder [n | n <- nodes, snLayer n == ly]) | ly <- layers ]

    outMap = M.fromListWith (flip (++)) [(slSource l, [l]) | l <- links]
    inMap = M.fromListWith (flip (++)) [(slTarget l, [l]) | l <- links]
    outs n = M.findWithDefault [] n outMap
    ins n = M.findWithDefault [] n inMap
    value n = max (sum (map slValue (ins n))) (sum (map slValue (outs n)))

    ky = minimum [ (ey1 - ey0 - fromIntegral (length col - 1) * py) / sum (map value col) | col <- columns ]
    width l = slValue l * ky
    kx = if length layers > 1 then (ex1 - ex0 - nw) / fromIntegral (length layers - 1) else 0
    x n = ex0 + fromIntegral (rank n) * kx

    -- initial placement: stack each column from the top, then spread the leftover space evenly
    initialYs :: Ys
    initialYs = M.fromList (concatMap place columns)
      where
        place col =
          let stacked = scanl (\y n -> y + value n * ky + py) ey0 col
              top = zip col stacked
              end = last stacked
              gap = (ey1 - end + py) / fromIntegral (length col + 1)
          in [ (n, (y + gap * fromIntegral (i + 1), y + gap * fromIntegral (i + 1) + value n * ky)) | (i, (n, y)) <- zip [0 :: Int ..] top ]

    y0Of ys n = fst (ys M.! n)
    sortedOut ys n = sortOn (y0Of ys . slTarget) (outs n)
    sortedIn ys n = sortOn (y0Of ys . slSource) (ins n)

    targetTop ys s t =
      let os = sortedOut ys s
          a = y0Of ys s - fromIntegral (length os - 1) * py / 2 + sum [width l + py | l <- takeWhile ((/= t) . slTarget) os]
      in a - sum [width l | l <- takeWhile ((/= s) . slSource) (sortedIn ys t)]
    sourceTop ys s t =
      let is = sortedIn ys t
          a = y0Of ys t - fromIntegral (length is - 1) * py / 2 + sum [width l + py | l <- takeWhile ((/= s) . slSource) is]
      in a - sum [width l | l <- takeWhile ((/= t) . slTarget) (sortedOut ys s)]

    shift n dy = M.adjust (\(a, b) -> (a + dy, b + dy)) n

    -- pull a node toward where its links are straight, weighted by flow and by layer distance
    pull alpha neighbours top ys n =
      let ws = [ (top ys s t * v, v) | (s, t, l) <- neighbours n, let v = slValue l * fromIntegral (abs (rank t - rank s)) ]
          w = sum (map snd ws)
      in if w > 0 then shift n ((sum (map fst ws) / w - y0Of ys n) * alpha) ys else ys

    relaxLeftToRight alpha beta ys0 =
      foldl' (\ys col -> resolveCollisions beta col (foldl' (pull alpha (\n -> [(slSource l, n, l) | l <- ins n]) targetTop) ys col))
             ys0 (drop 1 columns)
    relaxRightToLeft alpha beta ys0 =
      foldl' (\ys col -> resolveCollisions beta col (foldl' (pull alpha (\n -> [(n, slTarget l, l) | l <- outs n]) sourceTop) ys col))
             ys0 (reverse (take (length columns - 1) columns))

    -- keep a column in order, at least 'py' apart and inside the extent
    resolveCollisions alpha col ys0 =
      let n = length col
          nodeAt = Seq.fromList col
          i0 = n `div` 2
          at i = Seq.index nodeAt i
          up y i ys | i < 0 = ys
                    | otherwise = let nd = at i
                                      dy = (snd (ys M.! nd) - y) * alpha
                                  in if dy > 1e-6 then up (fst (ys M.! nd) - dy - py) (i - 1) (shift nd (negate dy) ys) else up (fst (ys M.! nd) - py) (i - 1) ys
          down y i ys | i >= n = ys
                      | otherwise = let nd = at i
                                        dy = (y - fst (ys M.! nd)) * alpha
                                    in if dy > 1e-6 then down (snd (ys M.! nd) + dy + py) (i + 1) (shift nd dy ys) else down (snd (ys M.! nd) + py) (i + 1) ys
          subject = at i0
          s1 = up (fst (ys0 M.! subject) - py) (i0 - 1) ys0
          s2 = down (snd (s1 M.! subject) + py) (i0 + 1) s1
          s3 = up ey1 (n - 1) s2
      in if n == 0 then ys0 else down ey0 0 s3

    finalYs :: Ys
    finalYs = foldl' step initialYs [0 .. pIterations ps - 1]
      where
        step ys i =
          let alpha = 0.99 ^^ i
              beta = max (1 - alpha) (fromIntegral (i + 1) / fromIntegral (pIterations ps))
          in relaxLeftToRight alpha beta (relaxRightToLeft alpha beta ys)

    -- link end points: out-links stack down the source, in-links stack down the target, each in breadth order
    outY0 = M.fromList (concat [ stack (y0Of finalYs n) (sortedOut finalYs n) | n <- ids ])
    inY1 = M.fromList (concat [ stack (y0Of finalYs n) (sortedIn finalYs n) | n <- ids ])
    stack top ls = [ (key l, c) | (l, c) <- zip ls (centres top (map width ls)) ]
    centres top ws = zipWith (\start w -> start + w / 2) (scanl (+) top ws) ws
    key l = (slSource l, slTarget l)
    link l = PLink (slSource l) (slTarget l) (slValue l) (width l)
                   (x (slSource l) + nw) (outY0 M.! key l) (x (slTarget l)) (inY1 M.! key l)
