-- | How many units a quarter you can carry, estimated from your own record rather than assumed.
--
-- A quarter "went well" when you completed nearly everything you took, withdrew from nothing and, where
-- it was graded, kept a B average. Your capacity is the heaviest load among the quarters that went well,
-- and it is only stated when enough of them agree that there is something to go on.
module Capacity
  ( TermLoad (..)
  , Rules (..)
  , Capacity (..)
  , defaultRules
  , loads
  , wentWell
  , estimateCapacity
  ) where

import Data.List (maximumBy)
import Data.Ord (comparing)
import Text.Read (readMaybe)

import Transcript

-- | One quarter as the record shows it.
data TermLoad = TermLoad
  { tlTerm :: String
  , tlAttempted :: Rational        -- ^ units taken, not counting classes dropped with a W
  , tlEarned :: Rational
  , tlWithdrawn :: Int             -- ^ classes dropped with a W
  , tlGpa :: Maybe Rational        -- ^ over graded units; Nothing when none were graded
  } deriving (Show, Eq)

data Rules = Rules
  { rlCompletion :: Rational       -- ^ share of attempted units that must be earned
  , rlGpa :: Rational              -- ^ least GPA, where the quarter was graded
  , rlMinTerms :: Int              -- ^ how many quarters that went well it takes to say
  , rlYears :: Int                 -- ^ how many years back from the newest quarter still count
  } deriving (Show, Eq)

-- | Nine tenths completed, a B average, two quarters of evidence, from the last five years.
defaultRules :: Rules
defaultRules = Rules (9 / 10) 3 2 5

data Capacity = Capacity
  { capUnits :: Maybe Double       -- ^ units a quarter, when the record is enough to say
  , capWell :: [TermLoad]          -- ^ the quarters that went well
  , capTerms :: [TermLoad]         -- ^ every quarter considered
  , capNote :: String              -- ^ the basis, in a sentence
  } deriving (Show, Eq)

-- | The quarters of a transcript, in the order it lists them.
loads :: Transcript -> [TermLoad]
loads = map one . trTerms
  where
    one t =
      let cs = tCourses t
          taken = filter ((/= "W") . cGrade) cs
      in TermLoad (tName t) (sum (map cAttempted taken)) (sum (map cEarned taken))
           (length (filter ((== "W") . cGrade) cs)) (gradedGpa (filter ((> 0) . gpaUnits) cs))

    -- quality points as printed, or else from the letter grade (Foothill's record prints none)
    gradedGpa cs = do
      pts <- sum <$> traverse points cs
      let u = sum (map gpaUnits cs)
      if u == 0 then Nothing else Just (pts / u)
    points c = case cPoints c of
      Just p -> Just p
      Nothing -> (* cAttempted c) <$> lookup (cGrade c) gradePoints
    gradePoints =
      [ ("A+", 4), ("A", 4), ("A-", 37 / 10), ("B+", 33 / 10), ("B", 3), ("B-", 27 / 10), ("C+", 23 / 10)
      , ("C", 2), ("C-", 17 / 10), ("D+", 13 / 10), ("D", 1), ("D-", 7 / 10), ("F", 0) ]

wentWell :: Rules -> TermLoad -> Bool
wentWell r l =
  tlAttempted l > 0
    && tlEarned l >= rlCompletion r * tlAttempted l
    && tlWithdrawn l == 0
    && maybe True (>= rlGpa r) (tlGpa l)

estimateCapacity :: Rules -> [TermLoad] -> Capacity
estimateCapacity r ls
  | length well < rlMinTerms r = Capacity Nothing well ls
      ("Not enough to say: " ++ show (length well) ++ " of the last " ++ show (length recent) ++ " quarters went well, and it takes "
        ++ show (rlMinTerms r) ++ " quarters.")
  | otherwise = Capacity (Just (fromRational (tlAttempted heaviest))) well ls
      ("Your heaviest quarter in the last " ++ show (rlYears r) ++ " years that went well: " ++ tlTerm heaviest ++ ", "
        ++ show (round (tlAttempted heaviest) :: Int) ++ " units, out of " ++ show (length well) ++ " that did.")
  where
    -- a quarter whose year cannot be read is kept
    yearOf l = case words (tlTerm l) of
      [] -> Nothing
      ws -> readMaybe (last ws) :: Maybe Int
    newest = case [y | Just y <- map yearOf ls] of
      [] -> Nothing
      ys -> Just (maximum ys)
    recent = [l | l <- ls, maybe True (\n -> maybe True (>= n - rlYears r + 1) (yearOf l)) newest]
    well = filter (wentWell r) recent
    heaviest = maximumBy (comparing tlAttempted) well
