-- | The road to the degree as a ladder of credits. Each column is a quarter: a bar of the credits already
-- earned, with the quarter's classes above it. Every class drops its units into the bar after it, so credits
-- accumulate from nothing to the full degree, and a thin line joins each class to the one it unlocks, so the
-- classes read as rungs rather than dead ends.
--
-- The columns run in time. They start with your Foothill transcript and, where it falls, your UCSC
-- transcript, whose units go into a bar of their own: Foothill has not ruled on them, so they are drawn but
-- not counted. The first two quarters (Winter and Spring 2027) have published schedules; the rest are planned
-- from the same quarter of an earlier year, standing in for what will be offered. Every quarter's classes are
-- the planner's picks, so a requirement still open after the last quarter shows as open, not as filler.
module River
  ( River (..)
  , Slice (..)
  , Origin (..)
  , sliceUnits
  , riverColours
  , withPalette
  , riverColumns
  , fromToday
  , buildRiver
  , buildRiverAccepting
  , riverGraph
  , riverPlaced
  , riverStyle
  , riverExtent
  , riverParams
  ) where

import Data.List (intercalate, isPrefixOf, nub)
import qualified Data.Map.Strict as M
import Text.Read (readMaybe)

import PlanReport (World (..), programSlots, scenario)
import Planner (Config (..), Fill (..), Pick (..), Plan (..), SlotInst (..), expand, planRolling)
import Prereq (codesIn)
import Programs (ProgramRef (..))
import Requirements (Assumption (..), Slot (..))
import Route (degreeUnits, offeringsOf)
import Sankey
import SankeySvg (Annotation (..), Color (..), Label (..), Style (..))
import Schedule (Offering (..))
import Transcript (Course (..), Term (..), Transcript (..), allCourses)

-- | What one quarter earns.
data Slice = Slice
  { scQuarter :: String
  , scCourses :: [(String, Double)]   -- ^ named courses and their units
  , scOther :: Double                 -- ^ units of requirements not yet named
  , scProjected :: Bool
  } deriving (Eq, Show)

sliceUnits :: Slice -> Double
sliceUnits s = sum (map snd (scCourses s)) + scOther s

-- | Where a column's credits come from.
data Origin = Foothill | Ucsc | Ahead deriving (Eq, Show)

data River = River
  { rvProgram :: String
  , rvPalette :: Int                 -- ^ which colour this programme gets: its place in the list, not its name
  , rvEarned :: Double
  , rvToGo :: Double
  , rvPast :: [Slice]                -- ^ the Foothill transcript so far, a slice per quarter that earned credit
  , rvUcsc :: [Slice]                -- ^ the UCSC transcript, likewise: not yet counted at Foothill
  , rvSlices :: [Slice]              -- ^ the quarters ahead
  , rvLadder :: [(String, String)]   -- ^ (course, the later course it unlocks), between named courses
  , rvFinish :: String
  , rvAccepted :: [String]           -- ^ UCSC courses counted as if Foothill accepted them (empty: none are)
  , rvNote :: Maybe String           -- ^ what the picture assumes, when it assumes something
  , rvOpen :: [Int]                  -- ^ requirements still to meet: today, then after each quarter ahead
  , rvOpenSlots :: [String]          -- ^ the requirements left after the last quarter planned (empty: the degree is done)
  } deriving (Eq, Show)

-- | The columns, left to right: both transcripts merged in time, then the quarters ahead.
riverColumns :: River -> [(Origin, Slice)]
riverColumns r = columns (rvPast r) (rvUcsc r) (rvSlices r)

columns :: [Slice] -> [Slice] -> [Slice] -> [(Origin, Slice)]
columns past ucsc ahead = merge [(Foothill, s) | s <- past] [(Ucsc, s) | s <- ucsc] ++ [(Ahead, s) | s <- ahead]
  where
    merge xs [] = xs
    merge [] ys = ys
    merge (x : xs) (y : ys)
      | key y < key x = y : merge (x : xs) ys
      | otherwise = x : merge xs (y : ys)
    key = termKey . scQuarter . snd

-- | "Fall 2008" as (2008, 3): a quarter's place in time.
termKey :: String -> (Int, Int)
termKey name = case words name of
  [season, year] -> (maybe 0 id (readMaybe year), maybe 0 id (lookup season [("Winter", 0), ("Spring", 1), ("Summer", 2), ("Fall", 3)]))
  _ -> (0, 0)

-- | One slice per quarter of a transcript that earned credit; repeats of a course in a quarter are summed.
history :: Transcript -> [Slice]
history t =
  [ Slice (tName term) cs 0 False
  | term <- trTerms t
  , let cs = merge [ (cSubject c ++ " " ++ cNumber c, fromRational (cEarned c)) | c <- tCourses term, cEarned c > 0 ]
  , not (null cs) ]
  where
    merge xs = [ (k, sum [v | (k', v) <- xs, k' == k]) | k <- nub (map fst xs) ]

-- | The ladder for one programme on today's audit (UCSC credit not counted).
buildRiver :: World -> FilePath -> ProgramRef -> IO River
buildRiver = buildRiverWith False

-- | The same if Foothill accepts the UCSC courses its equivalency list matches and you passed: their units
-- count as earned, they satisfy the slots the assumptions file names, and the planner runs again.
buildRiverAccepting :: World -> FilePath -> ProgramRef -> IO River
buildRiverAccepting = buildRiverWith True

-- | Which of 'riverColours' a programme draws in. Set it from the programme's place in the resolved
-- list: a colour must not be chosen by sniffing a display name for a major.
withPalette :: Int -> River -> River
withPalette i r = r { rvPalette = i }

-- | Strong colours for programmes, used in the order the programmes were resolved.
riverColours :: [(Int, Int, Int)]
riverColours = [(194, 89, 43), (43, 94, 167), (31, 122, 94), (126, 66, 150), (158, 46, 74)]

buildRiverWith :: Bool -> World -> FilePath -> ProgramRef -> IO River
buildRiverWith assume w dataDir prog = do
  ms <- programSlots w dataDir (prSlug prog)
  let name = prTitle prog
  let (cfg, applied) = scenario w ms assume
      p = planRolling 2 cfg
      terms = length (cfgOfferings cfg)
      offs = offeringsOf w
      past = history (wFoothill w)
      ucsc = history (wUcsc w)
      accepted = map asUcsc applied
      acceptedUnits = sum [u | s <- ucsc, (c, u) <- scCourses s, c `elem` accepted]
      earned = fromRational (sum (map cEarned (allCourses (wFoothill w)))) + acceptedUnits :: Double
      toGo = degreeUnits - earned
      planned t = [ (ofId (pkOffer k), fromRational (ofUnits (pkOffer k))) | k <- plPicks p, pkTerm k == t ]
      -- the quarters up to the last that has a class; the first two have a published schedule
      named = reverse (dropWhile (null . scCourses) (reverse [Slice (wTermNames w !! t) (planned t) 0 (t >= 2) | t <- [0 .. terms - 1]]))
      open = plUnfilled p
      -- when every requirement is met but the degree's units are not, the rest is free electives
      shortfall = toGo - sum (map sliceUnits named)
      slices = case reverse named of
        l : rest | null open, shortfall > 1e-9 -> reverse (l { scOther = shortfall } : rest)
        _ -> named
      -- requirements still to meet after each quarter, today's count first
      total = length (expand (cfgPrefs cfg) (cfgSlots cfg))
      takenBy t = [ofId (pkOffer k) | k <- plPicks p, pkTerm k <= t]
      left = total : [total - length [() | f <- plFills p, fiCourse f `elem` takenBy t] | t <- [0 .. length slices - 1]]
      everything = map snd (columns past ucsc slices)
      -- a course unlocks a later one when it is named in that one's prerequisites; an accepted UCSC course
      -- unlocks what needs the Foothill course it stands for
      standsFor = [(asUcsc a, asEquivalent a) | a <- applied]
      named' q = concatMap (map fst . scCourses) (take 1 (drop q everything))
      ladder = nub $
        [ (a, b)
        | (qb, s) <- zip [0 :: Int ..] everything, (b, _) <- scCourses s
        , Just o <- [M.lookup b offs], a <- codesIn (ofPrereq o)
        , (qa, t) <- zip [0 ..] everything, qa < qb, a `elem` map fst (scCourses t) ]
        ++
        [ (u, b)
        | (qb, s) <- zip [0 :: Int ..] everything, (b, _) <- scCourses s
        , Just o <- [M.lookup b offs]
        , (u, eqs) <- standsFor, any (`elem` codesIn (ofPrereq o)) eqs
        , qa <- [0 .. qb - 1], u `elem` named' qa ]
      note = if assume
        then Just ("Optimistic: assumes Foothill accepts " ++ show (length accepted) ++ " UCSC courses its equivalency list matches ("
                   ++ intercalate ", " accepted ++ "). Not yet ruled on.")
        else Nothing
      finish = if null open then maybe "now" scQuarter (lastMay slices) else "after " ++ last (wTermNames w)
  pure (River name 0 earned toGo past ucsc slices ladder finish accepted note left (map (slId . siSlot) open))
  where lastMay xs = if null xs then Nothing else Just (last xs)

-- | Bars @B:q@ (credits earned before column q) in column q-1, with the column's classes @C:q:course@ above
-- it. A class drops into the bar after it; the bar carries on and grows. The last bar is the whole degree.
-- UCSC classes drop into a bar of their own, @U:q@, which grows through the UCSC columns and ends there.
riverGraph :: River -> ([SNode], [SLink])
riverGraph r = (bars ++ pending ++ classes, links)
  where
    cols = riverColumns r
    n = length cols
    sliceAt q = snd (cols !! (q - 1))
    -- a class counts as earned unless it is a UCSC class Foothill has not accepted
    counts q c = fst (cols !! (q - 1)) /= Ucsc || c `elem` rvAccepted r
    names q = map fst (scCourses (sliceAt q)) ++ [ "electives" | scOther (sliceAt q) > 0 ]
    classUnits q c = case lookup c (scCourses (sliceAt q)) of
      Just u -> u
      Nothing -> scOther (sliceAt q)
    countedUnits q = sum [classUnits q c | c <- names q, counts q c]
    pendingUnits q = sum [classUnits q c | c <- names q, not (counts q c)]
    -- credits held before the first column
    start = rvEarned r - sum [countedUnits q | q <- [1 .. n], fst (cols !! (q - 1)) /= Ahead]
    base q = start + sum [countedUnits p | p <- [1 .. q - 1]]        -- credits earned before column q
    ubase q = sum [pendingUnits p | p <- [1 .. q - 1]]               -- UCSC credits awaiting a ruling
    pcols = [q | q <- [1 .. n], pendingUnits q > 0]
    uspan = case pcols of
      [] -> []
      p : _ -> [p + 1 .. maximum pcols + 1]
    bid q = "B:" ++ show q
    uid q = "U:" ++ show q
    cid q c = "C:" ++ show q ++ ":" ++ c
    -- no bar where nothing has been earned yet
    bars = [SNode (bid q) (q - 1) 100 | q <- [1 .. n + 1], base q > 0]
    pending = [SNode (uid q) (q - 1) 90 | q <- uspan]
    classes = [SNode (cid q c) (q - 1) i | q <- [1 .. n], (i, c) <- zip [0 ..] (names q)]
    links = concat
      [ [SLink (cid q c) (if counts q c then bid (q + 1) else uid (q + 1)) (classUnits q c) | c <- names q]
        ++ [SLink (bid q) (bid (q + 1)) (base q) | base q > 0]
        ++ [SLink (uid q) (uid (q + 1)) (ubase q) | q `elem` uspan, q + 1 `elem` uspan]
      | q <- [1 .. n] ]

-- | The same layout, plus a thin rung from each class to the one it unlocks, from its right edge to the
-- other's left edge. Rungs are links as far as drawing and animation go; the flows are untouched.
riverPlaced :: River -> Placed -> Placed
riverPlaced r p = p { pdLinks = pdLinks p ++ rungs }
  where
    classOf nid = drop 1 (dropWhile (/= ':') (drop 2 nid))
    node c = [x | x <- pdNodes p, "C:" `isPrefixOf` pnId x, classOf (pnId x) == c]
    mid x = (pnY0 x + pnY1 x) / 2
    rungs = [ PLink (pnId s) (pnId t) 0 3 (pnX1 s) (mid s) (pnX0 t) (mid t)
            | (a, b) <- rvLadder r, s <- take 1 (node a), t <- take 1 (node b) ]

-- | Look and captions for a laid-out ladder. Foothill's past is grey, UCSC's violet, planned quarters solid
-- in the programme's colour and projected ones pale.
riverStyle :: River -> Placed -> Style
riverStyle r placed = Style
  { stWidth = 1280, stHeight = 720
  , stNodeFill = nodeFill
  , stLinkFill = linkFill
  , stLabel = const (Label "" "" False)
  , stAnnotations = titleText ++ headers ++ concatMap caption (pdNodes placed) ++ finish }
  where
    cols = M.fromList (zip [1 :: Int ..] (riverColumns r))
    -- a heading over every column that holds a quarter, whether or not it has a bar yet
    headers = concat
      [ case M.lookup (layer + 1) cols of
          Just (origin, s) ->
            let (season, rest) = break (== ' ') (scQuarter s)
            in [ AText (centre n) (top - 46) season 12 True (if scProjected s then muted else ink) "middle"
               , AText (centre n) (top - 33) (drop 1 rest) 11 False (if origin == Ucsc then violetText else muted) "middle" ]
               ++ [AText (centre n) (top - 21) "projected" 9.5 False muted "middle" | scProjected s]
               ++ [AText (centre n) (top - 21) "UCSC" 9.5 True violetText "middle" | origin == Ucsc]
          Nothing -> []
      | (layer, n : _) <- M.toList (M.fromListWith (flip (++)) [(pnLayer x, [x]) | x <- pdNodes placed]) ]
    (sr, sg, sb) = riverColours !! (rvPalette r `mod` length riverColours)
    columnOf nid = case nid of
      'C' : ':' : rest -> let q = read (takeWhile (/= ':') rest) in (,) q <$> M.lookup q cols
      _ -> Nothing
    sliceOf = fmap (snd . snd) . columnOf
    originOf = fmap (fst . snd) . columnOf
    violet a = Color 130 105 175 a
    -- a UCSC class Foothill is assumed to accept is a stronger violet than one still awaiting a ruling
    acceptedClass nid = classOf nid `elem` rvAccepted r
    nodeFill nid
      | "U:" `isPrefixOf` nid = violet 0.55
      | otherwise = case (originOf nid, sliceOf nid) of
          (Just Ucsc, _) -> violet (if acceptedClass nid then 0.9 else 0.55)
          (Just Foothill, _) -> Color 120 130 142 1
          (_, Just s) -> Color sr sg sb (if scProjected s then 0.35 else 1)
          _ -> Color 70 86 107 0.9
    linkFill l
      | "C:" `isPrefixOf` plTarget l = Color 28 36 43 0.85                 -- a rung
      | "U:" `isPrefixOf` plSource l = violet 0.25
      | originOf (plSource l) == Just Ucsc = violet (if acceptedClass (plSource l) then 0.45 else 0.25)
      | originOf (plSource l) == Just Foothill = Color 138 148 160 0.35
      | Just s <- sliceOf (plSource l) = Color sr sg sb (if scProjected s then 0.22 else 0.5)
      | otherwise = Color 138 148 160 0.3
    ink = "#1C242B"
    muted = "#52606D"
    violetText = "#6B4FA0"
    whole x = show (round x :: Int)

    titleText =
      [ AText 40 52 "Your road to the degree" 28 True ink "start"
      , AText 40 76 (rvProgram r ++ "  ·  " ++ whole (rvEarned r) ++ " of " ++ whole degreeUnits ++ " units earned  ·  earliest finish " ++ rvFinish r) 14 False muted "start"
      , AText 40 98 legend 11 False muted "start" ]
      ++ [AText 40 122 s 12 True violetText "start" | Just s <- [rvNote r]]
    -- only the colours that are on the page
    legend = "Each class adds its units to your credits; a thin line joins a class to the one it unlocks."
      ++ (if null (rvPast r) then "" else " Grey: past.")
      ++ (if null (rvUcsc r) then "" else " Violet: UCSC, awaiting Foothill's ruling.")
      ++ " Pale: projected."

    top = minimum (190 : map pnY0 (pdNodes placed))
    centre n = (pnX0 n + pnX1 n) / 2

    -- a bar that carries on unchanged is captioned where it starts, not under every column it runs through
    barValues kind = M.fromList [ (read q :: Int, pnValue x) | x <- pdNodes placed, k : ':' : q <- [pnId x], k == kind ]
    earnedBars = barValues 'B'
    pendingBars = barValues 'U'

    caption n = case pnId n of
      'B' : ':' : q
        | M.lookup (read q - 1) earnedBars /= Just (pnValue n) ->
            [AText (centre n) (pnY1 n + 17) (whole (pnValue n) ++ " earned") 10.5 True ink "middle"]
        | otherwise -> []
      'U' : ':' : q ->
        let terminal = read q == fst (M.findMax pendingBars)
        in [AText (centre n) (pnY1 n + 15) (whole (pnValue n) ++ (if terminal then " pending" else "")) 10.5 True violetText "middle"]
      'C' : ':' : _ | Just s <- sliceOf (pnId n) ->
        let label = classOf (pnId n)
            fill = if scProjected s then muted else ink
        in [ AText (centre n) (pnY0 n - 16) label 10 (not (scProjected s)) fill "middle"
           , AText (centre n) (pnY0 n - 5) (whole (pnValue n) ++ "u") 9.5 False muted "middle" ]
      _ -> []
    classOf nid = drop 1 (dropWhile (/= ':') (drop 2 nid))

    -- the end of the ladder
    finish = case [n | n <- pdNodes placed, pnId n == "B:" ++ show (M.size cols + 1)] of
      n : _ -> [AText (centre n) (pnY1 n + 42) ("Degree · " ++ rvFinish r) 16 True (rgb sr sg sb) "middle"]
      [] -> []
    rgb a b c = '#' : concatMap hex2 [a, b, c]
    hex2 v = let digits = "0123456789abcdef" in [digits !! (v `div` 16), digits !! (v `mod` 16)]

-- | Where the ladder is drawn on the 1280 x 720 page: above for the quarter headings and below for the
-- credits earned and the degree.
riverExtent :: (Double, Double, Double, Double)
riverExtent = (30, 200, 1150, 580)

-- | Room between classes in a column for the caption above each.
riverParams :: (Double, Double, Double, Double) -> Params
riverParams ext = (defaultParams ext) { pNodePadding = 28 }

-- | The same ladder looked at from today: no history and no UCSC columns, just what you hold now as the first
-- bar and the quarters ahead. UCSC units that do not count yet get one line instead of a bar.
fromToday :: River -> River
fromToday r = r { rvPast = [], rvUcsc = [], rvLadder = [e | e@(a, b) <- rvLadder r, a `elem` ahead, b `elem` ahead], rvNote = note }
  where
    ahead = concatMap (map fst . scCourses) (rvSlices r)
    uncounted = sum [u | s <- rvUcsc r, (c, u) <- scCourses s, c `notElem` rvAccepted r]
    note
      | Just _ <- rvNote r = rvNote r
      | uncounted > 0 = Just ("Not counted yet: " ++ show (round uncounted :: Int) ++ " UCSC units awaiting Foothill's ruling")
      | otherwise = Nothing
