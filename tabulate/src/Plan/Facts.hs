{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}
-- | Normalized facts for the minimum-quarter degree planner (docs/degree-planner-design.md §3).
-- Every inferred, projected or assumed fact carries a 'Provenance'; nothing unknown is coerced to zero.
module Plan.Facts
  ( CourseId (..), Subject (..), TermId (..), SlotId (..), Crn (..), ClearanceKey (..)
  , HalfUnits (..), Season (..), DayOfWeek (..)
  , Provenance (..)
  , subjectOf
  , Modality (..), parseModality
  , DateRange (..), MeetingBlock (..), UnresolvedMeeting (..), SectionSchedule (..)
  , SectionEligibility (..), SectionFact (..)
  , PrereqClause (..), CoreqRule (..), ExclusionScope (..), CreditExclusion (..)
  , Transferability (..), UnitScope (..), ApplicabilityEvidence (..), CourseUnitRecord (..)
  , TranscriptGradeStatus (..)
  , SlotGroup (..), RequirementSlot (..)
  , HeldCourse (..), SlotGrant (..)
  , TermOfferingFact (..), CatalogFacts (..)
  ) where

import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Set (Set)
import Data.Text (Text)
import qualified Data.Text as T

newtype CourseId = CourseId Text deriving (Eq, Ord, Show)
newtype Subject = Subject Text deriving (Eq, Ord, Show)
newtype TermId = TermId Text deriving (Eq, Ord, Show)
newtype SlotId = SlotId Text deriving (Eq, Ord, Show)
newtype Crn = Crn Text deriving (Eq, Ord, Show)
newtype ClearanceKey = ClearanceKey Text deriving (Eq, Ord, Show)

-- | Exact half-unit ticks: 90 units is 180.
newtype HalfUnits = HalfUnits Int deriving (Eq, Ord, Show, Num)

data Season = Fall | Winter | Spring | Summer deriving (Eq, Ord, Show)
data DayOfWeek = Mon | Tue | Wed | Thu | Fri | Sat | Sun deriving (Eq, Ord, Show)

data Provenance
  = FromSource FilePath Text
  | FromAlias Text CourseId Provenance
  | FromHistoricalTerm TermId TermId Provenance   -- ^ source term, target term
  | FromScenario Text Text                        -- ^ rule, note
  deriving (Eq, Ord, Show)

-- | The subject is everything before the course number, so "C S 1A" is "C S".
subjectOf :: CourseId -> Subject
subjectOf (CourseId t) = Subject (T.unwords (dropLast (T.words t)))
  where
    dropLast [] = []
    dropLast [_] = []
    dropLast (x : xs) = x : dropLast xs

data Modality
  = InPerson
  | FullyOnlineAsync
  | FullyOnlineSync
  | FullyOnlineSyncAndAsync
  | OnlineInPersonExams
  | HybridInPersonWithAsyncOnline
  | ModalityUnknown Text
  deriving (Eq, Ord, Show)

parseModality :: Text -> Modality
parseModality raw = case T.toLower (T.strip raw) of
  "in-person" -> InPerson
  "fully online asynchronous" -> FullyOnlineAsync
  "fully online synchronous" -> FullyOnlineSync
  "fully online synch and async" -> FullyOnlineSyncAndAsync
  "online in person exams" -> OnlineInPersonExams
  "in-person some wkly online" -> HybridInPersonWithAsyncOnline
  "online some wkly in person" -> HybridInPersonWithAsyncOnline
  _ -> ModalityUnknown raw

-- | Inclusive yyyymmdd dates.
data DateRange = DateRange { drStart :: Int, drEnd :: Int } deriving (Eq, Ord, Show)

data MeetingBlock = MeetingBlock
  { mbDates :: DateRange
  , mbDays :: Set DayOfWeek
  , mbStartMin :: Int
  , mbEndMin :: Int
  } deriving (Eq, Ord, Show)

data UnresolvedMeeting = UnresolvedMeeting
  { umRoom :: Text
  , umType :: Text
  , umRawWhen :: Text
  , umReason :: Text
  } deriving (Eq, Ord, Show)

-- | A section can mix timed meetings, corroborated asynchronous work and components whose time is unknown.
data SectionSchedule = SectionSchedule
  { ssModality :: Modality
  , ssTimedMeetings :: [MeetingBlock]
  , ssVerifiedAsync :: Bool
  , ssUnresolved :: [UnresolvedMeeting]
  } deriving (Eq, Show)

data SectionEligibility = OpenSection | WaitlistSection | ClosedSection | DualEnrollmentHS
  deriving (Eq, Ord, Show)

data SectionFact = SectionFact
  { secCrn :: Crn
  , secCourse :: CourseId
  , secSchedule :: SectionSchedule
  , secEligibility :: SectionEligibility
  , secProvenance :: Provenance
  } deriving (Eq, Show)

-- | One CNF clause of a prerequisite: any alternative satisfies it.
data PrereqClause
  = AnyCourseOf (NonEmpty CourseId)
  | RequiresClearance ClearanceKey Text (Maybe (NonEmpty CourseId))
  deriving (Eq, Ord, Show)

-- | One-way: each rule constrains only the course it is attached to.
data CoreqRule
  = PriorOrConcurrent (NonEmpty CourseId)
  | RequireSameTerm (NonEmpty CourseId)
  | UnverifiedBareCoreq (NonEmpty CourseId) Text
  | ConditionalSupport ClearanceKey (NonEmpty CourseId) Text
  deriving (Eq, Ord, Show)

data ExclusionScope = EnrollmentBar | LegacyCodeAlias | UnverifiedAdvisory Text
  deriving (Eq, Ord, Show)

-- | Directed: 'exclSubject' may not be taken by someone holding 'exclTarget'.
data CreditExclusion = CreditExclusion
  { exclSubject :: CourseId
  , exclTarget :: CourseId
  , exclScope :: ExclusionScope
  , exclProvenance :: Provenance
  } deriving (Eq, Show)

data Transferability
  = TransferBoth | TransferCSU | TransferNone | TransferPending | TransferMissing | TransferOther Text
  deriving (Eq, Ord, Show)

data UnitScope = ScopeDegreeFloor Text | ScopeSlot SlotId deriving (Eq, Ord, Show)

data ApplicabilityEvidence
  = KnownApplicable HalfUnits Provenance
  | KnownNotApplicable Provenance
  | UnknownApplicability Text
  deriving (Eq, Show)

data CourseUnitRecord = CourseUnitRecord
  { curAttempted :: HalfUnits
  , curEarned :: HalfUnits
  , curTransferability :: Transferability
  , curScopedUnits :: Map UnitScope ApplicabilityEvidence
  } deriving (Eq, Show)

data TranscriptGradeStatus
  = GradePassingLetter Text
  | GradePassCredit Text
  | GradeInProgress
  | GradeDLike Text
  | GradeNonPassing Text
  | GradeUnrecognized Text
  deriving (Eq, Ord, Show)

data SlotGroup = GE | LabGE | Major deriving (Eq, Ord, Show)

data RequirementSlot = RequirementSlot
  { slotId :: SlotId
  , slotLabel :: Text
  , slotGroup :: SlotGroup
  , slotCodes :: Set CourseId
  , slotMinCourses :: Maybe Int
  , slotMinUnits :: Maybe HalfUnits
  , slotDistinctSubjects :: Bool
  , slotExcludedSubjects :: Set Subject
  , slotProvenance :: Provenance
  } deriving (Eq, Show)

data HeldCourse = HeldCourse
  { hcUnits :: Maybe CourseUnitRecord
  , hcProvenance :: Provenance
  } deriving (Eq, Show)

-- | Credit toward a slot without a course, e.g. an assumption's grants_slots.
data SlotGrant = SlotGrant
  { sgSlot :: SlotId
  , sgCount :: Int
  , sgUnits :: Maybe HalfUnits
  , sgProvenance :: Provenance
  , sgStatedBy :: Text   -- ^ what states it, e.g. the outside course of the assumption: @\"WRIT 2\"@
  } deriving (Eq, Show)

data TermOfferingFact
  = ExactTermSchedule TermId (Map CourseId [SectionFact]) Provenance
  | HistoricalSnapshot TermId Season (Set CourseId) Provenance
  deriving (Eq, Show)

data CatalogFacts = CatalogFacts
  { cfUnits :: Map CourseId CourseUnitRecord
  , cfPrereqs :: Map CourseId [PrereqClause]
  , cfCoreqs :: Map CourseId [CoreqRule]
  , cfExclusions :: [CreditExclusion]
  , cfOfferings :: [TermOfferingFact]
  } deriving (Eq, Show)
