-- | The closed, solver-independent planning problem and its results (docs/degree-planner-design.md §5–6).
module Plan.IR
  ( CompiledCoreq (..)
  , TermOfferingMode (..)
  , Problem (..)
  , CommittedSection (..), CommitmentNote (..), pinnedCourses
  , Relaxation (..), BoundReference (..), ModelKind (..)
  , PlannedCourse (..), PlannedTerm (..), PlanSolution (..)
  , OptimalityBounds (..), SolveOutcome (..), SolveResult (..), SolverBackend (..)
  , compileMutexGroups
  , sectionsConflict
  , conflictPairs
  , canonPair
  ) where

import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)

import Plan.Facts
import Plan.Scenario (DoubleCountPolicy (..), ElectiveReference, Standing (..))

data CompiledCoreq
  = CqPriorOrConcurrent (NonEmpty CourseId)
  | CqRequireSameTerm (NonEmpty CourseId)
  deriving (Eq, Ord, Show)

data TermOfferingMode
  = SectionConstrained (Map CourseId [SectionFact]) (Set (Crn, Crn))   -- ^ conflict pairs as 'canonPair'
  | CourseProjected (Map CourseId Provenance)
  deriving (Eq, Show)

data Problem = Problem
  { probTerms :: [TermId]
  , probPlannable :: Set CourseId                       -- ^ disjoint from 'probHeld'
  , probHeld :: Map CourseId Provenance
  , probSlotGrants :: [SlotGrant]
  , probAttemptedUnits :: Map CourseId HalfUnits        -- ^ term caps and the pass-2 objective
  , probEarnedUnits :: Map CourseId HalfUnits
  , probDegreeFloorUnits :: Map CourseId HalfUnits      -- ^ populated when 'probDegreeUnitFloor' is Just
  , probSlotUnits :: Map (SlotId, CourseId) HalfUnits   -- ^ populated for every unit-based slot, held courses too
  , probSlots :: [RequirementSlot]
  , probMutexGroups :: [Set SlotId]
  , probPrereqs :: Map CourseId [NonEmpty CourseId]     -- ^ CNF, after clearances
  , probCoreqs :: Map CourseId [CompiledCoreq]
  , probEnrollmentBars :: Map CourseId (Set CourseId)   -- ^ course -> courses whose credit bars it
  , probOfferings :: Map TermId TermOfferingMode
  , probTermCaps :: Map TermId HalfUnits
  , probDegreeUnitFloor :: Maybe (HalfUnits, HalfUnits) -- ^ (floor, qualifying units already earned)
  , probAllowSlack :: Bool
  , probModelKind :: ModelKind
  , probAssumptions :: [Provenance]
  , probCommitted :: [CommittedSection]
    -- ^ sections the student already holds. The rest of the problem is already shaped around them: a
    -- counted one is its course's only offering, clashing sections of other courses are gone from the
    -- term, and the cap makes room. What is left for a solver is 'pinnedCourses'.
  } deriving (Eq, Show)

-- | A stated section found in its term's schedule, and what a reader must know about it.
data CommittedSection = CommittedSection
  { csTerm :: TermId
  , csCrn :: Crn
  , csCourse :: CourseId
  , csStanding :: Standing
  , csAttempted :: Maybe HalfUnits   -- ^ the course's fixed catalog units; 'Nothing' when no loaded snapshot fixes them
  , csCounted :: Bool                -- ^ every plan takes the course here: registered, and not already held
  , csNotes :: [CommitmentNote]
  } deriving (Eq, Show)

data CommitmentNote
  = PrerequisiteNotShown Text
    -- ^ a prerequisite that neither the record nor an earlier registration meets, in the catalog's words;
    -- the commitment is kept regardless
  | OverlapsCommitted Crn    -- ^ another stated section of the term whose published meetings collide with it
  | MeetingTimeUnresolved    -- ^ one of its meetings has no published time, so nothing was checked against it
  | AlreadyHeld
    -- ^ the record already counts the course: a registration reserves its time and units and adds
    -- nothing; a waitlist only keeps its time free
  deriving (Eq, Show)

-- | The courses every plan must take, each in its term and section: the registered sections of courses
-- not already held.
pinnedCourses :: Problem -> Map CourseId (TermId, Crn)
pinnedCourses prob = M.fromList
  [(csCourse c, (csTerm c, csCrn c)) | c <- probCommitted prob, csCounted c]

-- | Provably enlarges the feasible set of a named reference problem.
data Relaxation
  = RelaxedUnnamedElectiveUnits (Map TermId HalfUnits)
  | RelaxedUnresolvedMeetings [TermId]
  | RelaxedSectionConflicts [TermId]
  deriving (Eq, Show)

data BoundReference = RefExactSameScenario | RefWithElectiveUniverse ElectiveReference
  deriving (Eq, Show)

data ModelKind = ExactModel | RelaxedModel BoundReference (NonEmpty Relaxation)
  deriving (Eq, Show)

data PlannedCourse = PlannedCourse
  { pcCourse :: CourseId
  , pcCrn :: Maybe Crn
  , pcAttempted :: HalfUnits
  , pcEarned :: HalfUnits
  , pcFloorUnits :: Maybe HalfUnits   -- ^ Just exactly when the problem has a degree floor
  } deriving (Eq, Ord, Show)

data PlannedTerm = PlannedTerm
  { ptTerm :: TermId
  , ptCourses :: [PlannedCourse]
  , ptElectiveSlack :: HalfUnits
  } deriving (Eq, Show)

data PlanSolution = PlanSolution
  { solCompletionQuarter :: Int           -- ^ last quarter with a course or slack; 0 for an empty plan
  , solAttemptedUnits :: HalfUnits
  , solEarnedUnits :: HalfUnits
  , solDegreeFloorUnits :: Maybe HalfUnits
  , solTerms :: [PlannedTerm]
  , solSlotAssignments :: Map SlotId [CourseId]
  } deriving (Eq, Show)

data OptimalityBounds = OptimalityBounds
  { obLowerBoundQuarters :: Maybe Int
  , obLowerBoundUnits :: Maybe HalfUnits
  , obStopReason :: Text
  } deriving (Eq, Show)

data SolveOutcome
  = ProvenOptimal PlanSolution [PlanSolution]                -- ^ one optimum and every other tie
  | FeasibleNotProvenOptimal PlanSolution OptimalityBounds   -- ^ stopped early with an incumbent
  | ProvenInfeasible [Text]
  | Unknown Text                                             -- ^ stopped early with no incumbent
  | SolverFailure Text                                       -- ^ the backend returned a plan the validator rejects
  deriving (Eq, Show)

data SolveResult = SolveResult
  { srModelKind :: ModelKind
  , srAssumptions :: [Provenance]
  , srOutcome :: SolveOutcome
  } deriving (Eq, Show)

data SolverBackend = SolverBackend
  { backendName :: Text
  , solveTwoPass :: Problem -> IO SolveResult
  }

-- | GE and major slots each take a course once; with GE/major double counting off, a course may also not
-- serve a major slot and the lab slot together. Lab-exempt slots may share a course with a GE slot.
compileMutexGroups :: DoubleCountPolicy -> [RequirementSlot] -> [Set SlotId]
compileMutexGroups policy slots =
  filter ((> 1) . S.size) (base ++ extraMutexSets policy)
  where
    isLab s = slotGroup s == LabGE || slotId s `S.member` labExemptSlotIds policy
    geNonLab = S.fromList [slotId s | s <- slots, slotGroup s /= Major, not (isLab s)]
    geLab = S.fromList [slotId s | s <- slots, slotGroup s /= Major, isLab s]
    major = S.fromList [slotId s | s <- slots, slotGroup s == Major]
    base
      | allowGeAndMajor policy = [geNonLab, major]
      | otherwise = [geNonLab `S.union` major, geLab `S.union` major]

-- | Two sections conflict when some pair of timed meetings shares dates, a weekday and a time.
sectionsConflict :: SectionFact -> SectionFact -> Bool
sectionsConflict a b = or
  [ overlaps x y | x <- ssTimedMeetings (secSchedule a), y <- ssTimedMeetings (secSchedule b) ]
  where
    overlaps x y =
      drStart (mbDates x) <= drEnd (mbDates y) && drStart (mbDates y) <= drEnd (mbDates x)
        && not (S.disjoint (mbDays x) (mbDays y))
        && mbStartMin x < mbEndMin y && mbStartMin y < mbEndMin x

canonPair :: (Crn, Crn) -> (Crn, Crn)
canonPair (a, b) = if a <= b then (a, b) else (b, a)

-- | Conflicting section pairs of different courses in one term.
conflictPairs :: Map CourseId [SectionFact] -> Set (Crn, Crn)
conflictPairs secs = S.fromList
  [ canonPair (secCrn a, secCrn b)
  | (c1, as) <- M.toList secs, (c2, bs) <- M.toList secs, c1 < c2
  , a <- as, b <- bs, sectionsConflict a b ]
