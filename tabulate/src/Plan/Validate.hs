-- | Check a returned plan against every constraint of its 'Problem' (docs/degree-planner-design.md §8).
-- Written independently of any solver, so a solver's output can be trusted only after it passes here.
module Plan.Validate
  ( ValidationError (..)
  , UnitKind (..)
  , validateSolution
  ) where

import Data.List.NonEmpty (NonEmpty)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust)
import Data.Set (Set)
import qualified Data.Set as S

import Plan.Facts
import Plan.IR

data UnitKind = Attempted | Earned | DegreeFloor deriving (Eq, Show)

data ValidationError
  = HorizonMismatch [TermId] [TermId]
  | NotPlannable TermId CourseId
  | HeldCourseScheduled TermId CourseId
  | TakenTwice CourseId
  | UnitsUnknown TermId CourseId UnitKind
  | UnitsMismatch TermId CourseId UnitKind (Maybe HalfUnits) (Maybe HalfUnits)   -- ^ problem, plan
  | NoOfferings TermId
  | NotOffered TermId CourseId
  | MissingCrn TermId CourseId
  | UnexpectedCrn TermId CourseId Crn
  | UnknownCrn TermId CourseId Crn
  | SectionConflict TermId Crn Crn
  | CommitmentNotKept TermId CourseId Crn                 -- ^ a registered course the plan does not take there, in that section
  | NegativeSlack TermId HalfUnits
  | SlackNotAllowed TermId HalfUnits
  | NoTermCap TermId
  | CapExceeded TermId HalfUnits HalfUnits                -- ^ load, cap
  | PrereqUnmet TermId CourseId (NonEmpty CourseId)
  | CoreqUnmet TermId CourseId CompiledCoreq
  | EnrollmentBarred TermId CourseId CourseId             -- ^ course, the held or taken course that bars it
  | SlotUnassigned SlotId
  | UnknownSlot SlotId
  | SlotCourseRepeated SlotId CourseId
  | SlotCourseNotCompleted SlotId CourseId
  | SlotCourseIneligible SlotId CourseId
  | SlotSubjectExcluded SlotId CourseId
  | SlotSubjectRepeated SlotId Subject
  | SlotTooFewCourses SlotId Int Int                      -- ^ have, need
  | SlotUnitsUnknown SlotId CourseId
  | SlotTooFewUnits SlotId HalfUnits HalfUnits            -- ^ have, need
  | MutexViolated CourseId [SlotId]
  | FloorUnmet HalfUnits HalfUnits                        -- ^ have, need
  | SummaryCompletionMismatch Int Int                     -- ^ reported, actual
  | SummaryUnitsMismatch UnitKind (Maybe HalfUnits) (Maybe HalfUnits)
  deriving (Eq, Show)

validateSolution :: Problem -> PlanSolution -> Either (NonEmpty ValidationError) ()
validateSolution prob sol = maybe (Right ()) Left . NE.nonEmpty $ concat
  [ [HorizonMismatch (probTerms prob) (map ptTerm (solTerms sol)) | probTerms prob /= map ptTerm (solTerms sol)]
  , termErrors prob sol
  , commitmentErrors prob sol
  , slotErrors prob sol
  , floorErrors prob sol
  , summaryErrors prob sol
  ]

-- | Every registered course is in the plan, in its own term and section.
commitmentErrors :: Problem -> PlanSolution -> [ValidationError]
commitmentErrors prob sol =
  [ CommitmentNotKept t c crn
  | (c, (t, crn)) <- M.toList (pinnedCourses prob)
  , not (any (\pt -> ptTerm pt == t && any (\pc -> pcCourse pc == c && pcCrn pc == Just crn) (ptCourses pt)) (solTerms sol)) ]

hasFloor :: Problem -> Bool
hasFloor = isJust . probDegreeUnitFloor

unitOf :: Problem -> UnitKind -> CourseId -> Maybe HalfUnits
unitOf prob k c = M.lookup c $ case k of
  Attempted -> probAttemptedUnits prob
  Earned -> probEarnedUnits prob
  DegreeFloor -> probDegreeFloorUnits prob

termErrors :: Problem -> PlanSolution -> [ValidationError]
termErrors prob sol = reverse errs
  where
    (_, _, errs) = foldl' step (M.keysSet (probHeld prob), S.empty, []) (solTerms sol)
    step (before, seen, acc) pt =
      let t = ptTerm pt
          taken = map pcCourse (ptCourses pt)
          takenSet = S.fromList taken
          dups = [c | (i, c) <- zip [0 :: Int ..] taken, c `S.member` seen || c `elem` take i taken]
          es = concat
            [ map TakenTwice dups
            , concatMap (courseErrors t) (ptCourses pt)
            , offeringErrors prob t (ptCourses pt)
            , slackErrors t (ptElectiveSlack pt)
            , capErrors t pt
            , [PrereqUnmet t c cl | c <- taken, cl <- M.findWithDefault [] c (probPrereqs prob), not (any (`S.member` before) cl)]
            , [CoreqUnmet t c q | c <- taken, q <- M.findWithDefault [] c (probCoreqs prob), not (coreqMet before takenSet q)]
            , [ EnrollmentBarred t c b | c <- taken, b <- S.toList (M.findWithDefault S.empty c (probEnrollmentBars prob))
              , b /= c, b `S.member` before || b `S.member` takenSet ]
            ]
      in (before `S.union` takenSet, seen `S.union` takenSet, reverse es ++ acc)
    courseErrors t pc =
      let c = pcCourse pc
          check k got = case unitOf prob k c of
            Nothing -> [UnitsUnknown t c k]
            Just u | Just u == got -> []
                   | otherwise -> [UnitsMismatch t c k (Just u) got]
          floorCheck
            | hasFloor prob = check DegreeFloor (pcFloorUnits pc)
            | otherwise = [UnitsMismatch t c DegreeFloor Nothing (pcFloorUnits pc) | isJust (pcFloorUnits pc)]
      in [NotPlannable t c | not (c `S.member` probPlannable prob)]
           ++ [HeldCourseScheduled t c | c `M.member` probHeld prob]
           ++ check Attempted (Just (pcAttempted pc))
           ++ check Earned (Just (pcEarned pc))
           ++ floorCheck
    slackErrors t s =
      [NegativeSlack t s | s < 0] ++ [SlackNotAllowed t s | s > 0, not (probAllowSlack prob)]
    capErrors t pt = case M.lookup t (probTermCaps prob) of
      Nothing -> [NoTermCap t]
      Just cap ->
        let load = sum [fromMaybe 0 (unitOf prob Attempted (pcCourse pc)) | pc <- ptCourses pt] + max 0 (ptElectiveSlack pt)
        in [CapExceeded t load cap | load > cap]

coreqMet :: Set CourseId -> Set CourseId -> CompiledCoreq -> Bool
coreqMet before taken (CqPriorOrConcurrent alts) = any (\a -> a `S.member` before || a `S.member` taken) alts
coreqMet _ taken (CqRequireSameTerm alts) = any (`S.member` taken) alts

offeringErrors :: Problem -> TermId -> [PlannedCourse] -> [ValidationError]
offeringErrors prob t pcs = case M.lookup t (probOfferings prob) of
  Nothing -> [NoOfferings t | not (null pcs)]
  Just (CourseProjected offered) -> concat
    [ [NotOffered t (pcCourse pc) | not (pcCourse pc `M.member` offered)]
      ++ [UnexpectedCrn t (pcCourse pc) crn | Just crn <- [pcCrn pc]]
    | pc <- pcs ]
  Just (SectionConstrained secs conflicts) ->
    let perCourse pc = case (M.lookup (pcCourse pc) secs, pcCrn pc) of
          (Nothing, _) -> [NotOffered t (pcCourse pc)]
          (Just _, Nothing) -> [MissingCrn t (pcCourse pc)]
          (Just ss, Just crn) -> [UnknownCrn t (pcCourse pc) crn | crn `notElem` map secCrn ss]
        crns = [crn | pc <- pcs, Just crn <- [pcCrn pc]]
        clashes = [ SectionConflict t a b | (i, a) <- zip [0 :: Int ..] crns, b <- drop (i + 1) crns
                  , canonPair (a, b) `S.member` S.map canonPair conflicts ]
    in concatMap perCourse pcs ++ clashes

slotErrors :: Problem -> PlanSolution -> [ValidationError]
slotErrors prob sol =
  [SlotUnassigned (slotId s) | s <- probSlots prob, not (slotId s `M.member` assigned)]
    ++ [UnknownSlot sid | sid <- M.keys assigned, sid `notElem` map slotId (probSlots prob)]
    ++ concatMap one (probSlots prob)
    ++ concatMap mutex (probMutexGroups prob)
  where
    assigned = solSlotAssignments sol
    completed = M.keysSet (probHeld prob) `S.union` S.fromList [pcCourse pc | pt <- solTerms sol, pc <- ptCourses pt]
    one s = case M.lookup (slotId s) assigned of
      Nothing -> []
      Just cs ->
        let sid = slotId s
            uniq = S.toList (S.fromList cs)
            have = length uniq
            subjects = map subjectOf uniq
            unitLookups = [(c, M.lookup (sid, c) (probSlotUnits prob)) | c <- uniq]
            haveUnits = sum [u | (_, Just u) <- unitLookups]
        in [SlotCourseRepeated sid c | (i, c) <- zip [0 :: Int ..] cs, c `elem` take i cs]
             ++ [SlotCourseNotCompleted sid c | c <- uniq, not (c `S.member` completed)]
             ++ [SlotCourseIneligible sid c | c <- uniq, not (c `S.member` slotCodes s)]
             ++ [SlotSubjectExcluded sid c | c <- uniq, subjectOf c `S.member` slotExcludedSubjects s]
             ++ [ SlotSubjectRepeated sid j | slotDistinctSubjects s
                , (i, j) <- zip [0 :: Int ..] subjects, j `elem` take i subjects ]
             ++ [SlotTooFewCourses sid have k | Just k <- [slotMinCourses s], have < k]
             ++ case slotMinUnits s of
                  Nothing -> []
                  Just need ->
                    [SlotUnitsUnknown sid c | (c, Nothing) <- unitLookups]
                      ++ [SlotTooFewUnits sid haveUnits need | haveUnits < need]
    mutex grp =
      let uses = M.fromListWith (flip (++))
            [ (c, [sid]) | sid <- S.toList grp, c <- S.toList (S.fromList (M.findWithDefault [] sid assigned)) ]
      in [MutexViolated c sids | (c, sids) <- M.toList uses, length sids > 1]

plannedTotal :: Problem -> UnitKind -> PlanSolution -> HalfUnits
plannedTotal prob k sol =
  sum [fromMaybe 0 (unitOf prob k (pcCourse pc)) | pt <- solTerms sol, pc <- ptCourses pt]
    + sum (map (max 0 . ptElectiveSlack) (solTerms sol))

floorErrors :: Problem -> PlanSolution -> [ValidationError]
floorErrors prob sol = case probDegreeUnitFloor prob of
  Nothing -> []
  Just (need, earned) ->
    let have = earned + plannedTotal prob DegreeFloor sol
    in [FloorUnmet have need | have < need]

summaryErrors :: Problem -> PlanSolution -> [ValidationError]
summaryErrors prob sol =
  [SummaryCompletionMismatch (solCompletionQuarter sol) lastUsed | solCompletionQuarter sol /= lastUsed]
    ++ [SummaryUnitsMismatch Attempted (Just (solAttemptedUnits sol)) (Just att) | solAttemptedUnits sol /= att]
    ++ [SummaryUnitsMismatch Earned (Just (solEarnedUnits sol)) (Just ern) | solEarnedUnits sol /= ern]
    ++ [SummaryUnitsMismatch DegreeFloor (solDegreeFloorUnits sol) flr | solDegreeFloorUnits sol /= flr]
  where
    lastUsed = foldl' (\m (i, pt) -> if null (ptCourses pt) && ptElectiveSlack pt == 0 then m else i) 0
                      (zip [1 ..] (solTerms sol))
    att = plannedTotal prob Attempted sol
    ern = plannedTotal prob Earned sol
    flr = if hasFloor prob then Just (plannedTotal prob DegreeFloor sol) else Nothing
