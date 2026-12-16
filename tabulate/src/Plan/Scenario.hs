{-# LANGUAGE OverloadedStrings #-}
-- | Assumptions and policies chosen per planning run (docs/degree-planner-design.md §4).
module Plan.Scenario
  ( Scenario (..)
  , TermCapSource (..), resolveTermCap
  , TBAPolicy (..), OfferingProjection (..), SeasonProjection (..), DoubleCountPolicy (..)
  , ElectiveReference (..), ElectivePolicy (..)
  , BareCoreqPolicy (..), ApplicabilityPolicy (..), GradePolicy (..)
  , SectionHold (..), Standing (..)
  ) where

import Data.Map.Strict (Map)
import Data.Ratio (denominator, numerator)
import Data.Set (Set)
import Data.Text (Text)
import qualified Data.Text as T

import qualified Capacity as Cap
import Commitment (Standing (..))
import Plan.Facts

data Scenario = Scenario
  { scenHorizon :: [(TermId, Season)]
  , scenHeldCourses :: Map CourseId HeldCourse
  , scenSlotGrants :: [SlotGrant]
  , scenQualifyingEarnedUnits :: (HalfUnits, Provenance)
  , scenDegreeUnitFloor :: Maybe (HalfUnits, UnitScope)   -- ^ the floor, and whose units count toward it
  , scenTermCaps :: Map TermId TermCapSource
  , scenClearedChecks :: Map ClearanceKey Provenance
  , scenCommitments :: [SectionHold]   -- ^ sections the student already holds; each term must have an exact schedule
  , scenAllowedStatuses :: Set SectionEligibility
  , scenTBAPolicy :: TBAPolicy
  , scenOfferingProjection :: OfferingProjection
  , scenDoubleCount :: DoubleCountPolicy
  , scenElectives :: ElectivePolicy
  , scenBareCoreqs :: BareCoreqPolicy
  , scenApplicability :: ApplicabilityPolicy
  , scenGradePolicy :: GradePolicy
  } deriving (Eq, Show)

-- | A section the student already holds a place in, in one horizon term, as the request states it; what
-- each standing means for a plan is in "Commitment".
data SectionHold = SectionHold
  { holdTerm :: TermId
  , holdCrn :: Crn
  , holdStanding :: Standing
  } deriving (Eq, Ord, Show)

-- | A unit cap is either stated, or estimated from the student's own record. The estimate is not a college limit.
data TermCapSource
  = ExplicitTermCap HalfUnits Provenance
  | FromCapacityHeuristic Cap.Capacity
  deriving (Eq, Show)

-- | The cap in half-units, from the exact loads behind the estimate rather than its rounded 'Cap.capUnits'.
resolveTermCap :: TermCapSource -> Either Text (HalfUnits, Provenance)
resolveTermCap (ExplicitTermCap u prov) = Right (u, prov)
resolveTermCap (FromCapacityHeuristic cap) = case (Cap.capUnits cap, Cap.capWell cap) of
  (Nothing, _) -> Left ("the record gives no capacity estimate: " <> T.pack (Cap.capNote cap))
  (Just _, []) -> Left "a capacity estimate with no quarters behind it"
  (Just _, ws)
    | denominator doubled == 1 ->
        Right ( HalfUnits (fromInteger (numerator doubled))
              , FromScenario "capacity-heuristic" ("estimated from the record, not a college limit: " <> T.pack (Cap.capNote cap)) )
    | otherwise -> Left ("capacity estimate is not a whole number of half-units: " <> T.pack (show heaviest))
    where
      heaviest = maximum (map Cap.tlAttempted ws)
      doubled = heaviest * 2

data TBAPolicy = RejectUnresolvedMeetings | IgnoreUnresolvedMeetingsAsRelaxation
  deriving (Eq, Ord, Show)

-- | A horizon term with no exact schedule is projected by its season; a season the map leaves out cannot be.
data OfferingProjection = ExactSchedulesOnly | ProjectBySeason (Map Season SeasonProjection)
  deriving (Eq, Show)

-- | What an unpublished term of one season is taken to offer.
data SeasonProjection
  = ProjectFrom TermId   -- ^ the course list of this loaded historical snapshot
  | NothingOffered       -- ^ no snapshot of the season exists, so the term runs nothing
  deriving (Eq, Show)

data DoubleCountPolicy = DoubleCountPolicy
  { allowGeAndMajor :: Bool
  , labExemptSlotIds :: Set SlotId
  , extraMutexSets :: [Set SlotId]
  } deriving (Eq, Show)

-- | The elective universe an unnamed-slack relaxation stands in for.
data ElectiveReference = RefConcretePool (Set CourseId) Provenance | RefAnyNonSlotCourse
  deriving (Eq, Show)

data ElectivePolicy
  = NoExtraElectives
  | ConcreteElectives (Set CourseId) Provenance
  | RelaxedElectiveSlack ElectiveReference
  deriving (Eq, Show)

data BareCoreqPolicy = RejectUnverifiedBareCoreq | AssumeSameTerm | AssumePriorOrConcurrent
  deriving (Eq, Ord, Show)

data ApplicabilityPolicy
  = FailOnUnknown
  | ApplicabilityOverrides (Map (CourseId, UnitScope) (HalfUnits, Provenance))
  deriving (Eq, Show)

data GradePolicy = GradePolicy
  { countPassCredit :: Bool
  , countInProgress :: Bool
  , countDGrades :: Bool
  } deriving (Eq, Show)
