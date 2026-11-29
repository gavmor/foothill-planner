-- | Render figures from parsed transcripts as aligned plain text.
module Report
  ( render
  , fixed
  , termMismatches
  , summary
  , Summary (..)
  ) where

import Data.List (sortOn)
import qualified Data.Map.Strict as M
import Data.Ratio (denominator, numerator)
import Transcript

data Summary = Summary
  { sCourses     :: Int
  , sAttempted   :: Rational
  , sEarned      :: Rational
  , sCreditworthy :: Rational   -- earned at C- or better
  , sGradeDUnits :: Rational
  , sNoCredit    :: Int         -- F, W, NP courses
  , sGpa         :: Maybe Rational
  } deriving (Show, Eq)

summary :: Transcript -> Summary
summary t = Summary
  { sCourses = length cs
  , sAttempted = sum (map cAttempted cs)
  , sEarned = sum (map cEarned cs)
  , sCreditworthy = sum [cEarned c | c <- cs, isCreditworthy c]
  , sGradeDUnits = sum [cEarned c | c <- cs, isGradeD c]
  , sNoCredit = length [() | c <- cs, cGrade c `elem` ["F", "W", "NP"]]
  , sGpa = gpaOf cs
  }
  where cs = allCourses t

-- | Terms whose recomputed GPA (to 2 decimals) differs from the GPA printed on the document.
termMismatches :: Transcript -> [String]
termMismatches t =
  [ tName tm
  | tm <- trTerms t
  , Just p <- [tPrintedGpa tm]
  , Just g <- [termGpa tm]
  , fixed 2 g /= fixed 2 p
  ]

-- | Round half-up to n decimals.
fixed :: Int -> Rational -> String
fixed n r = sign ++ show whole ++ (if n > 0 then "." ++ pad (show frac) else "")
  where
    scale = 10 ^ n :: Integer
    scaled = floor (abs r * fromInteger scale + 1 / 2) :: Integer
    (whole, frac) = scaled `divMod` scale
    sign = if r < 0 && scaled /= 0 then "-" else ""
    pad s = replicate (n - length s) '0' ++ s

units :: Rational -> String
units r
  | denominator r == 1 = show (numerator r)
  | otherwise = fixed 2 r

gpaStr :: Maybe Rational -> String
gpaStr = maybe "-" (fixed 2)

padR, padL :: Int -> String -> String
padR n s = s ++ replicate (n - length s) ' '
padL n s = replicate (n - length s) ' ' ++ s

row :: [(Int, Bool, String)] -> String
row = unwords . map (\(w, left, s) -> if left then padR w s else padL w s)

render :: Transcript -> String
render t = unlines $
  [ "== " ++ trInstitution t ]
  ++ [""] ++ ["Per term"]
  ++ [ row [(14, True, "term"), (7, False, "courses"), (5, False, "att"), (6, False, "earned"), (7, False, "gpa-u"), (6, False, "calc"), (7, False, "printed")] ]
  ++ [ row [ (14, True, tName tm), (7, False, show (length cs)), (5, False, units (sum (map cAttempted cs)))
           , (6, False, units (sum (map cEarned cs))), (7, False, units (sum (map gpaUnits cs)))
           , (6, False, gpaStr (termGpa tm)), (7, False, gpaStr (tPrintedGpa tm)) ]
     | tm <- trTerms t, let cs = tCourses tm ]
  ++ [""] ++ ["Grades"]
  ++ [ row [(6, True, g), (7, False, show n), (6, False, units u)] | (g, (n, u)) <- gradeRows ]
  ++ [""] ++ ["By subject (earned units, GPA)"]
  ++ [ row [(6, True, subj), (7, False, units u), (6, False, gpaStr (gpaOf cs))] | (subj, u, cs) <- subjectRows ]
  ++ [""] ++ ["Totals"]
  ++ [ "courses                " ++ show (sCourses s)
     , "attempted units        " ++ units (sAttempted s)
     , "earned units           " ++ units (sEarned s)
     , "earned, C- or better   " ++ units (sCreditworthy s)
     , "earned at grade D      " ++ units (sGradeDUnits s)
     , "F / W / NP courses     " ++ show (sNoCredit s)
     , "GPA calc / printed     " ++ gpaStr (sGpa s) ++ " / " ++ gpaStr (trPrintedGpa t)
     ]
  where
    s = summary t
    cs0 = allCourses t
    gradeRows =
      sortOn (gradeOrder . fst)
        (M.toList (M.fromListWith (\(a, b) (c, d) -> (a + c, b + d))
          [(cGrade c, (1 :: Int, cEarned c)) | c <- cs0]))
    subjectRows =
      [ (subj, sum (map cEarned cs), cs)
      | (subj, cs) <- sortOn (negate . sum . map cEarned . snd) (M.toList (M.fromListWith (flip (++)) [(cSubject c, [c]) | c <- cs0]))
      ]

gradeOrder :: String -> Int
gradeOrder g = length (takeWhile (/= g) order)
  where order = ["A", "A-", "B+", "B", "B-", "C+", "C", "C-", "D", "F", "P", "NP", "W", "IP"]
