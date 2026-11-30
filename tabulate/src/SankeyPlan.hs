-- | The planner's output as a Sankey graph: Winter course -> path -> Spring course, flow = units.
-- A "path" is one plan (a program, with or without UCSC credit counted).
module SankeyPlan
  ( PathPlan (..)
  , PathGraph (..)
  , Kind (..)
  , pathGraph
  , programPlans
  , kindOf
  , PickFacts (..)
  , pickFacts
  , titleCase
  ) where

import Data.Char (toLower, toUpper)
import Data.List (nub)
import qualified Data.Map.Strict as M

import PlanReport (World, programSlots, scenario)
import Planner (Pick (..), Plan (..), plan)
import Prereq (PrereqStatus (..))
import Sankey
import SankeySvg (Label (..))
import Schedule

-- | One column-1 node: a plan, named by program and scenario.
data PathPlan = PathPlan { ppName :: String, ppSub :: String, ppPlan :: Plan }

-- | For each (program, display name): its plan on today's audit, then with UCSC credit counted.
programPlans :: World -> FilePath -> [(String, String)] -> IO [PathPlan]
programPlans w dataDir progs = sequence
  [ do ms <- programSlots w dataDir prog
       let (cfg, _) = scenario w ms assume
       pure (PathPlan name sub (plan cfg))
  | (prog, name) <- progs
  , (assume, sub) <- [(False, "audit as is"), (True, "if UCSC counts")] ]

data Kind = KMath | KWrite | KTheatre | KScience | KPath | KOther deriving (Eq, Show)

data PathGraph = PathGraph
  { pgNodes  :: [SNode]
  , pgLinks  :: [SLink]
  , pgLabels :: M.Map String Label
  , pgKinds  :: M.Map String Kind
  } deriving (Show)

-- | Colour class of a course, by subject.
kindOf :: String -> Kind
kindOf course = case words course of
  s : _ | s `elem` ["MATH", "STAT"] -> KMath
        | s == "ENGL" -> KWrite
        | s == "THTR" -> KTheatre
        | s `elem` ["CHEM", "PHYS", "BIOL", "ASTR", "GEOL"] -> KScience
  _ -> KOther

-- | Node ids are @W:course:crn@, @S:course:crn@ and @P:index@; layers 0, 1 and 2. Within a column nodes are
-- ordered by first appearance across the given paths.
--
-- A Winter course reaches a Spring course when some plan takes both. Each plan spreads a Winter course's
-- units over its Spring courses in proportion to their units, and the links of all plans between the same
-- two courses are one link of the summed flow (the layout keeps one link per pair of nodes). A Spring course
-- sends its own units to the path of every plan that takes it.
pathGraph :: [PathPlan] -> PathGraph
pathGraph paths = PathGraph nodes links labels kinds
  where
    picksOf :: Int -> PathPlan -> [Pick]
    picksOf term p = [k | k <- plPicks (ppPlan p), pkTerm k == term]
    courseId :: Int -> Pick -> String
    courseId term k = prefix term ++ ":" ++ ofId (pkOffer k) ++ ":" ++ secCrn (pkSection k)
    prefix :: Int -> String
    prefix t = if t == 0 then "W" else "S"
    pathId :: Int -> String
    pathId i = "P:" ++ show i
    firstSeen term = nubOn fst [(courseId term k, k) | p <- paths, k <- picksOf term p]
    column term layer = [SNode i layer o | (o, (i, _)) <- zip [0 ..] (firstSeen term)]
    nodes = column 0 0 ++ column 1 1 ++ [SNode (pathId i) 2 i | (i, _) <- zip [0 :: Int ..] paths]
    shares = [ ((courseId 0 w, courseId 1 s), units w * units s / springUnits)
             | p <- paths, let ss = picksOf 1 p, let springUnits = sum (map units ss), springUnits > 0
             , w <- picksOf 0 p, s <- ss ]
    winterToSpring = [ SLink a b (sum [v | (pair', v) <- shares, pair' == pair])
                     | pair@(a, b) <- nubOn id (map fst shares) ]
    springToPath = [ SLink (courseId 1 k) (pathId i) (units k) | (i, p) <- zip [0 ..] paths, k <- picksOf 1 p ]
    links = winterToSpring ++ springToPath
    units k = fromRational (ofUnits (pkOffer k))
    labels = M.fromList $
      [ (i, courseLabel k) | term <- [0, 1], (i, k) <- firstSeen term ]
      ++ [ (pathId i, Label (ppName p) (ppSub p ++ " · " ++ unitText (sum (plUnits (ppPlan p)))) False) | (i, p) <- zip [0 :: Int ..] paths ]
    kinds = M.fromList $
      [ (i, kindOf (ofId (pkOffer k))) | term <- [0, 1], (i, k) <- firstSeen term ]
      ++ [ (pathId i, KPath) | (i, _) <- zip [0 :: Int ..] paths ]
    unitText u = show (round u :: Int) ++ " units"

-- | The first element for each key, in order.
nubOn :: Eq b => (a -> b) -> [a] -> [a]
nubOn f = go []
  where
    go _ [] = []
    go seen (x : xs) | f x `elem` seen = go seen xs
                     | otherwise = x : go (f x : seen) xs

courseLabel :: Pick -> Label
courseLabel k = Label (ellipsize 44 (ofId o ++ " · " ++ titleCase (ofTitle o))) sub flag
  where
    o = pkOffer k
    PickFacts when' crn seats _ check = pickFacts k
    flag = check
    sub = when' ++ " · CRN " ++ crn ++ (if null seats then "" else " · " ++ seats)

-- | What you need to register for a pick: when it meets, its CRN, its seats, and whether a human must check
-- its prerequisite (placement and the like).
data PickFacts = PickFacts { pfWhen :: String, pfCrn :: String, pfSeats :: String, pfWaitlist :: String, pfCheck :: Bool }

pickFacts :: Pick -> PickFacts
pickFacts k = PickFacts when' (secCrn s) seats waitlist check
  where
    s = pkSection k
    check = case pkStatus k of PrCheck _ -> True; _ -> False
    when' = case nub [mRaw m | m <- secMeetings s, mRaw m /= "TBA TBA"] of
      [] -> map toLower (secModality s)
      rs -> concatMap id (take 1 rs)
    seats = takeWhile (/= ';') (secSeats s)
    -- what follows the semicolon: "10 of 10 waitlist seats open"
    waitlist = dropWhile (== ' ') (drop 1 (dropWhile (/= ';') (secSeats s)))

-- | "PRECALCULUS III" -> "Precalculus III"; small words stay lower-case after the first.
titleCase :: String -> String
titleCase = unwords . zipWith word [0 :: Int ..] . words
  where
    word i w
      | all (`elem` "IVX") w = w
      | i > 0 && map toLower w `elem` ["and", "or", "of", "in", "to", "the", "through", "for"] = map toLower w
      | otherwise = case map toLower w of
          c : cs -> toUpper c : cs
          [] -> []

-- | Cut to at most n characters, ending in an ellipsis when shortened.
ellipsize :: Int -> String -> String
ellipsize n s | length s <= n = s
              | otherwise = take (n - 1) s ++ "…"
