-- | Read a PESC CollegeTranscript v1.8.0 document and compute figures from it.
-- All arithmetic is exact ('Rational'); rounding happens only when rendering.
module Transcript
  ( Course (..)
  , Term (..)
  , Transcript (..)
  , parseTranscript
  , gpaUnits
  , creditEarned
  , termGpa
  , gpaOf
  , allCourses
  , isCreditworthy
  , isGradeD
  ) where

import Data.List (find)
import Data.Maybe (fromMaybe, mapMaybe)
import Numeric (readFloat)
import Text.XML.Light

data Course = Course
  { cSubject   :: String
  , cNumber    :: String
  , cTitle     :: String
  , cGrade     :: String
  , cAttempted :: Rational
  , cEarned    :: Rational
  , cPoints    :: Maybe Rational
  } deriving (Show, Eq)

data Term = Term
  { tName       :: String
  , tCourses    :: [Course]
  , tPrintedGpa :: Maybe Rational
  } deriving (Show, Eq)

data Transcript = Transcript
  { trInstitution :: String
  , trTerms       :: [Term]
  , trPrintedGpa  :: Maybe Rational
  } deriving (Show, Eq)

-- Namespace-insensitive child lookup: PESC puts the root in a namespace, children unqualified.
child :: String -> Element -> Maybe Element
child n = find ((== n) . qName . elName) . elChildren

children :: String -> Element -> [Element]
children n = filter ((== n) . qName . elName) . elChildren

path :: [String] -> Element -> Maybe Element
path ns e = foldl (\acc n -> acc >>= child n) (Just e) ns

text :: [String] -> Element -> Maybe String
text ns e = strContent <$> path ns e

decimal :: String -> Maybe Rational
decimal s = case readFloat s of
  [(r, "")] -> Just r
  _         -> Nothing

parseCourse :: Element -> Maybe Course
parseCourse e = do
  subj <- text ["CourseSubjectAbbreviation"] e
  num  <- text ["CourseNumber"] e
  grade <- text ["CourseAcademicGrade"] e
  att  <- text ["CourseCreditValue"] e >>= decimal
  earned <- text ["CourseCreditEarned"] e >>= decimal
  pure Course
    { cSubject = subj
    , cNumber = num
    , cTitle = fromMaybe "" (text ["CourseTitle"] e)
    , cGrade = grade
    , cAttempted = att
    , cEarned = earned
    , cPoints = text ["CourseQualityPointsEarned"] e >>= decimal
    }

parseTerm :: Element -> Term
parseTerm e = Term
  { tName = fromMaybe "?" (text ["AcademicSessionDetail", "SessionName"] e)
  , tCourses = mapMaybe parseCourse (children "Course" e)
  , tPrintedGpa = child "AcademicSummary" e >>= text ["GPA", "GradePointAverage"] >>= decimal
  }

-- | Parse a PESC CollegeTranscript document.
parseTranscript :: String -> Either String Transcript
parseTranscript src = do
  root <- maybe (Left "not well-formed XML") Right (parseXMLDoc src)
  rec' <- maybe (Left "no Student/AcademicRecord") Right (path ["Student", "AcademicRecord"] root)
  pure Transcript
    { trInstitution = fromMaybe "?" (text ["TransmissionData", "Source", "Organization", "OrganizationName"] root)
    , trTerms = map parseTerm (children "AcademicSession" rec')
    , trPrintedGpa = child "AcademicSummary" rec' >>= text ["GPA", "GradePointAverage"] >>= decimal
    }

allCourses :: Transcript -> [Course]
allCourses = concatMap tCourses . trTerms

-- | Units counted in a GPA: attempted, minus grades that carry no grade points.
gpaUnits :: Course -> Rational
gpaUnits c
  | cGrade c `elem` ["W", "NP", "P", "IP"] = 0
  | otherwise = cAttempted c

creditEarned :: Course -> Rational
creditEarned = cEarned

-- | Earned units usable toward GE/major requirements: C- or better.
isCreditworthy :: Course -> Bool
isCreditworthy c = cGrade c `elem` ["A", "A-", "B+", "B", "B-", "C+", "C", "C-"] && cEarned c > 0

isGradeD :: Course -> Bool
isGradeD = (== "D") . cGrade

-- | Exact GPA of a set of courses, if every course carries quality points and some units count.
gpaOf :: [Course] -> Maybe Rational
gpaOf cs = do
  pts <- sum <$> traverse cPoints cs
  let u = sum (map gpaUnits cs)
  if u == 0 then Nothing else Just (pts / u)

termGpa :: Term -> Maybe Rational
termGpa = gpaOf . tCourses
