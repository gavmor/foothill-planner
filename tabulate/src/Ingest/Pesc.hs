-- | Build and validate PESC CollegeTranscript v1.8.0 XML.
--
-- Standard: https://pesc.org/college-transcript/ (CollegeTranscript_v1.8.0.zip holds the XSD).
-- The output is a structured copy of an unofficial record, not a signed document; the transmission
-- fields name the real source and a placeholder destination.
module Ingest.Pesc
  ( PescCourse (..)
  , PescSession (..)
  , PescSummary (..)
  , PescDoc (..)
  , buildPesc
  , writePesc
  , validatePesc
  , decStr
  ) where

import Data.Maybe (catMaybes, fromMaybe, listToMaybe)
import Data.Time (defaultTimeLocale, formatTime, getZonedTime)
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)
import Text.XML.Light

data PescCourse = PescCourse
  { pcSubject :: String
  , pcNumber  :: String
  , pcTitle   :: String
  , pcGrade   :: String
  , pcValue   :: Rational        -- credit value (attempted)
  , pcEarned  :: Rational
  , pcPoints  :: Maybe Rational  -- quality points, when the source states them
  }

-- | A GPA block; every field optional because sources differ (a degree audit gives only the GPA).
data PescSummary = PescSummary
  { psAttempted :: Maybe Rational
  , psEarned    :: Maybe Rational
  , psGpa       :: String
  , psPoints    :: Maybe Rational
  , psGpaUnits  :: Maybe Rational
  }

data PescSession = PescSession
  { ssDesignator :: String       -- "2008-10"
  , ssSuffix     :: String       -- "04"
  , ssName       :: String       -- "Fall 2008"
  , ssCourses    :: [PescCourse]
  , ssSummary    :: Maybe PescSummary
  }

data PescDoc = PescDoc
  { pdDocumentId  :: String
  , pdSource      :: String
  , pdDestination :: String
  , pdPersonId    :: String
  , pdFirst       :: String
  , pdMiddle      :: String
  , pdLast        :: String
  , pdCareer      :: PescSummary
  , pdSessions    :: [PescSession]
  }

-- | Shortest exact decimal for a rational with a terminating expansion: 5 -> "5", 47/20 -> "2.35".
decStr :: Rational -> String
decStr r = fromMaybe (show (fromRational r :: Double)) (listToMaybe [fmt n | n <- [0 .. 12 :: Int], isInt (r * 10 ^ n)])
  where
    isInt x = x == fromInteger (round x)
    fmt 0 = show (round r :: Integer)
    fmt n = let scaled = round (abs r * 10 ^ n) :: Integer
                (w, f) = scaled `divMod` (10 ^ n)
                frac = let s = show f in replicate (n - length s) '0' ++ s
            in (if r < 0 then "-" else "") ++ show w ++ "." ++ frac

leaf :: String -> String -> Element
leaf name txt = unode name txt

gpaElement :: PescSummary -> Element
gpaElement s = unode "GPA" (catMaybes
  [ leaf "CreditHoursAttempted" . decStr <$> psAttempted s
  , leaf "CreditHoursEarned" . decStr <$> psEarned s
  , Just (leaf "GradePointAverage" (psGpa s))
  , leaf "TotalQualityPoints" . decStr <$> psPoints s
  , leaf "CreditHoursforGPA" . decStr <$> psGpaUnits s ])

summaryElement :: PescSummary -> Element
summaryElement s = unode "AcademicSummary"
  [ leaf "AcademicSummaryType" "SenderOnly", leaf "AcademicSummaryLevel" "Undergraduate", gpaElement s ]

courseElement :: PescCourse -> Element
courseElement c = unode "Course" (catMaybes
  [ Just (leaf "CourseCreditBasis" "Regular")
  , Just (leaf "CourseCreditUnits" "Quarter")
  , Just (leaf "CourseCreditLevel" "Undergraduate")
  , Just (leaf "CourseCreditValue" (decStr (pcValue c)))
  , Just (leaf "CourseCreditEarned" (decStr (pcEarned c)))
  , Just (leaf "CourseAcademicGrade" (pcGrade c))
  , leaf "CourseQualityPointsEarned" . decStr <$> pcPoints c
  , Just (leaf "CourseSubjectAbbreviation" (pcSubject c))
  , Just (leaf "CourseNumber" (pcNumber c))
  , Just (leaf "CourseTitle" (pcTitle c)) ])

sessionElement :: PescSession -> Element
sessionElement s = unode "AcademicSession" (
  [ unode "AcademicSessionDetail"
      [ leaf "SessionDesignator" (ssDesignator s), leaf "SessionDesignatorSuffix" (ssSuffix s)
      , leaf "SessionName" (ssName s), leaf "SessionType" "Quarter" ] ]
  ++ map courseElement (ssCourses s)
  ++ maybe [] (\x -> [summaryElement x]) (ssSummary s))

-- | The document as an element tree. @created@ is the xs:dateTime to stamp.
buildPesc :: String -> PescDoc -> Element
buildPesc created d = Element (QName "CollegeTranscript" (Just ns) (Just "ColTrn"))
  [Attr (QName "ColTrn" Nothing (Just "xmlns")) ns]
  (map Elem [transmission, student]) Nothing
  where
    ns = "urn:org:pesc:message:CollegeTranscript:v1.8.0"
    org name = unode "Organization" [leaf "OrganizationName" name]
    transmission = unode "TransmissionData"
      [ leaf "DocumentID" (pdDocumentId d), leaf "CreatedDateTime" created
      , leaf "DocumentTypeCode" "StudentRequest", leaf "TransmissionType" "Original"
      , unode "Source" [org (pdSource d)], unode "Destination" [org (pdDestination d)] ]
    person = unode "Person"
      [ leaf "SchoolAssignedPersonID" (pdPersonId d)
      , unode "Name"
          [ leaf "FirstName" (pdFirst d), leaf "MiddleName" (pdMiddle d), leaf "LastName" (pdLast d)
          , leaf "CompositeName" (pdLast d ++ ", " ++ pdFirst d ++ " " ++ pdMiddle d) ] ]
    record = unode "AcademicRecord" (
      [ unode "StudentLevel" [leaf "StudentLevelCode" "Postsecondary"], summaryElement (pdCareer d) ]
      ++ map sessionElement (pdSessions d))
    student = unode "Student" [person, record]

-- | Write the document (stamped with the current time) to a file.
writePesc :: FilePath -> PescDoc -> IO ()
writePesc out d = do
  now <- getZonedTime
  let created = formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%S%Ez" now
  writeFile out (ppTopElement (buildPesc created d))

-- | Validate against PESC's XSD with xmllint; Left carries xmllint's complaint.
validatePesc :: FilePath -> FilePath -> IO (Either String ())
validatePesc xsd out = do
  (code, _, err) <- readProcessWithExitCode "xmllint" ["--noout", "--schema", xsd, out] ""
  pure (case code of
    ExitSuccess -> Right ()
    ExitFailure _ -> Left err)
