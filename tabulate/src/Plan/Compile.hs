{-# LANGUAGE OverloadedStrings #-}
-- | Facts + scenario -> a closed 'Problem' (docs/degree-planner-design.md §7). Unknown units fail the
-- compile; nothing unknown is read as zero.
module Plan.Compile
  ( CompileError (..)
  , compileProblem
  , unitRecordFor
  , verifyRelaxes
  ) where

import Data.List (nub)
import Data.List.NonEmpty (NonEmpty (..))
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (isJust)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Plan.Commitments
import Plan.Facts
import Plan.IR
import Plan.Scenario

data CompileError
  = EmptyHorizon
  | CommitmentRejected HoldError
  | DuplicateTerm TermId
  | MissingTermCap TermId
  | TermCapUnresolved TermId Text
  | NegativeUnits CourseId
  | DualEnrollmentNotAllowedInScenario
  | MissingCourseUnits CourseId
  | UnknownGrantSlot SlotId
  | SlotGrantMissingUnits SlotId
  | UnknownDegreeFloorApplicability CourseId UnitScope Text
  | UnknownSlotApplicability SlotId CourseId Text
  | MissingTermSchedule TermId
  | MissingHistoricalSnapshot TermId Season
  | InvalidElectiveReference CourseId Text
  | UncheckableElectiveReference
  deriving (Eq, Show)

compileProblem :: CatalogFacts -> [RequirementSlot] -> Scenario -> Either CompileError Problem
compileProblem facts rawSlots scen = do
  let horizon = scenHorizon scen
      termIds = map fst horizon
  case horizon of
    [] -> Left EmptyHorizon
    _ -> Right ()
  case [t | (i, t) <- zip [0 :: Int ..] termIds, t `elem` take i termIds] of
    (t : _) -> Left (DuplicateTerm t)
    [] -> Right ()
  if DualEnrollmentHS `S.member` scenAllowedStatuses scen then Left DualEnrollmentNotAllowedInScenario else Right ()
  caps <- traverse (\t -> case M.lookup t (scenTermCaps scen) of
                       Nothing -> Left (MissingTermCap t)
                       Just src -> either (Left . TermCapUnresolved t) (\cp -> Right (t, cp)) (resolveTermCap src))
                   termIds
  slots <- applyGrants (scenSlotGrants scen) rawSlots
  holds <- either (Left . CommitmentRejected) Right (resolveHolds facts scen)
  let held = scenHeldCourses scen
      heldSet = M.keysSet held
      floorScope = snd <$> scenDegreeUnitFloor scen
      -- A course the student is registered in is taken as stated: it is plannable whatever the catalog
      -- says of its prerequisites, and the dependency closure stops at it as it does at a held course.
      pinnedCs = pinnedSet holds
  (electiveSeeds, slack, electiveProvs) <- electives facts floorScope (scenElectives scen)
  let seeds = (S.unions (map slotCodes slots) `S.union` electiveSeeds) `S.difference` (heldSet `S.union` pinnedCs)
      deps = closeDependencies facts scen (heldSet `S.union` pinnedCs) seeds
      plannable = M.keysSet (dcPrereqs deps) `S.union` pinnedCs
      unitRec = unitRecordFor facts held
      recOf c = maybe (Left (MissingCourseUnits c)) Right (unitRec c)
  plannableRecs <- traverse (\c -> (,) c <$> recOf c) (S.toList plannable)
  mapM_ (\(c, r) -> if curAttempted r < 0 || curEarned r < 0 then Left (NegativeUnits c) else Right ()) plannableRecs
  floorUnits <- case scenDegreeUnitFloor scen of
    Nothing -> Right M.empty
    Just (_, scope) -> M.fromList <$> traverse
      (\(c, r) -> (,) c <$> applicable c scope r (UnknownDegreeFloorApplicability c scope)) plannableRecs
  slotUnits <- M.fromList . concat <$> traverse
    (\s -> case slotMinUnits s of
        Nothing -> Right []
        Just _ -> traverse
          (\c -> do
              let scope = ScopeSlot (slotId s)
                  err = UnknownSlotApplicability (slotId s) c
                  noRecord
                    | c `S.member` heldSet = "held with no unit record of its own; the catalog course's units are not used for it"
                    | otherwise = "no unit record"
              r <- maybe (Left (err noRecord)) Right (unitRec c)
              u <- applicable c scope r err
              Right ((slotId s, c), u))
          (S.toList (slotCodes s `S.intersection` (plannable `S.union` heldSet))))
    slots
  (offerings, tbaTerms, projTerms, projProvs) <- compileOfferings facts scen holds plannable
  let bars = M.fromListWith S.union
        [ (exclSubject e, S.singleton (exclTarget e))
        | e <- cfExclusions facts, exclScope e == EnrollmentBar, exclSubject e `S.member` plannable
        , not (exclSubject e `S.member` pinnedCs) ]
      heldCaps = [(t, capWithHolds holds facts t u) | (t, (u, _)) <- caps]
      relaxations =
        [RelaxedUnnamedElectiveUnits M.empty | isJust slack]
          ++ [RelaxedUnresolvedMeetings tbaTerms | not (null tbaTerms)]
          ++ [RelaxedSectionConflicts projTerms | not (null projTerms)]
      kind = case NE.nonEmpty relaxations of
        Nothing -> ExactModel
        Just rs -> RelaxedModel (maybe RefExactSameScenario RefWithElectiveUniverse slack) rs
  Right Problem
    { probTerms = termIds
    , probPlannable = plannable
    , probHeld = M.map hcProvenance held
    , probSlotGrants = scenSlotGrants scen
    , probAttemptedUnits = M.fromList [(c, curAttempted r) | (c, r) <- plannableRecs]
    , probEarnedUnits = M.fromList [(c, curEarned r) | (c, r) <- plannableRecs]
    , probDegreeFloorUnits = floorUnits
    , probSlotUnits = slotUnits
    , probSlots = slots
    , probMutexGroups = compileMutexGroups (scenDoubleCount scen) slots
    , probPrereqs = M.filter (not . null) (dcPrereqs deps)
    , probCoreqs = M.filter (not . null) (dcCoreqs deps)
    , probEnrollmentBars = bars
    , probOfferings = offerings
    , probTermCaps = M.fromList [(t, u) | (t, (u, _)) <- heldCaps]
    , probDegreeUnitFloor = (\(fl, _) -> (fl, fst (scenQualifyingEarnedUnits scen))) <$> scenDegreeUnitFloor scen
    , probAllowSlack = isJust slack
    , probModelKind = kind
    , probAssumptions = nub $
        [snd (scenQualifyingEarnedUnits scen) | isJust (scenDegreeUnitFloor scen)]
          ++ map hcProvenance (M.elems held)
          ++ map sgProvenance (scenSlotGrants scen)
          ++ [p | (_, (_, p)) <- caps]
          ++ dcAssumptions deps
          ++ electiveProvs
          ++ projProvs
          ++ holdAssumptions holds
          ++ concat [notes | (_, (_, notes)) <- heldCaps]
    , probCommitted = committedSections holds facts (scenClearedChecks scen)
    }
  where
    applicable c scope r err = case M.lookup scope (curScopedUnits r) of
      Just (KnownApplicable u _) | u >= 0 -> Right u
                                 | otherwise -> Left (NegativeUnits c)
      Just (KnownNotApplicable _) -> Right 0
      other -> case scenApplicability scen of
        ApplicabilityOverrides m | Just (u, _) <- M.lookup (c, scope) m -> Right u
        _ -> Left (err (case other of
                          Just (UnknownApplicability why) -> why
                          _ -> "no applicability evidence for " <> T.pack (show scope)))

-- | The unit record a course compiles with. A held course has only its own record: an assumed equivalent
-- held with no units does not borrow the catalog course's figure, which would invent credit.
unitRecordFor :: CatalogFacts -> Map CourseId HeldCourse -> CourseId -> Maybe CourseUnitRecord
unitRecordFor facts held c = maybe (M.lookup c (cfUnits facts)) hcUnits (M.lookup c held)

-- | Grants count toward a slot: fewer courses needed and, for a unit slot, only grants with stated units help.
applyGrants :: [SlotGrant] -> [RequirementSlot] -> Either CompileError [RequirementSlot]
applyGrants grants slots = do
  mapM_ (\g -> if sgSlot g `elem` map slotId slots then Right () else Left (UnknownGrantSlot (sgSlot g))) grants
  traverse reduce slots
  where
    reduce s = foldl (\acc g -> acc >>= one g) (Right s) [g | g <- grants, sgSlot g == slotId s]
    one g s = do
      units <- case (slotMinUnits s, sgUnits g) of
        (Nothing, _) -> Right Nothing
        (Just need, Just u) -> Right (Just (max 0 (need - u)))
        (Just _, Nothing) -> Left (SlotGrantMissingUnits (slotId s))
      Right s { slotMinCourses = (\k -> max 0 (k - sgCount g)) <$> slotMinCourses s, slotMinUnits = units }

-- | Seeds a concrete pool adds, the slack reference (if any), and provenance used.
electives :: CatalogFacts -> Maybe UnitScope -> ElectivePolicy
          -> Either CompileError (Set CourseId, Maybe ElectiveReference, [Provenance])
electives facts floorScope policy = case policy of
  NoExtraElectives -> Right (S.empty, Nothing, [])
  ConcreteElectives pool prov -> Right (pool, Nothing, [prov])
  RelaxedElectiveSlack RefAnyNonSlotCourse -> Left UncheckableElectiveReference
  RelaxedElectiveSlack ref@(RefConcretePool pool prov) -> do
    mapM_ check (S.toList pool)
    Right (S.empty, Just ref, [prov])
  where
    check c = case M.lookup c (cfUnits facts) of
      Nothing -> Left (InvalidElectiveReference c "no unit record")
      Just r
        | curAttempted r < 0 || curEarned r < 0 -> Left (InvalidElectiveReference c "negative units")
        | otherwise -> case floorScope of
            Nothing -> Right ()
            Just scope -> case M.lookup scope (curScopedUnits r) of
              Just (KnownApplicable u _)
                | u <= curAttempted r -> Right ()
                | otherwise -> Left (InvalidElectiveReference c "counts more toward the degree than it takes in a quarter")
              Just (KnownNotApplicable _) -> Right ()
              _ -> Left (InvalidElectiveReference c "unknown degree-floor units")

data Deps = Deps
  { dcPrereqs :: Map CourseId [NonEmpty CourseId]
  , dcCoreqs :: Map CourseId [CompiledCoreq]
  , dcAssumptions :: [Provenance]
  }

-- | Close the plannable set under prerequisites and corequisites. A course is dropped when it has no unit
-- record, an uncleared prose-only prerequisite, or an unverified bare corequisite the scenario rejects.
closeDependencies :: CatalogFacts -> Scenario -> Set CourseId -> Set CourseId -> Deps
closeDependencies facts scen held = go (Deps M.empty M.empty []) S.empty . S.toList
  where
    cleared k = k `M.member` scenClearedChecks scen
    go acc _ [] = acc
    go acc seen (c : rest)
      | c `S.member` seen || c `S.member` held = go acc seen rest
      | otherwise = case compileOne c of
          Nothing -> go acc (S.insert c seen) rest
          Just (pre, co, provs) ->
            let next = [a | cl <- pre, a <- NE.toList cl] ++ [a | q <- co, a <- NE.toList (coreqAlts q)]
            in go acc { dcPrereqs = M.insert c pre (dcPrereqs acc)
                      , dcCoreqs = M.insert c co (dcCoreqs acc)
                      , dcAssumptions = dcAssumptions acc ++ provs }
                  (S.insert c seen) (rest ++ next)
    coreqAlts (CqPriorOrConcurrent as) = as
    coreqAlts (CqRequireSameTerm as) = as
    compileOne c
      | not (c `M.member` cfUnits facts) = Nothing
      | otherwise = do
          let rules = M.findWithDefault [] c (cfCoreqs facts)
              supportKeys = [k | ConditionalSupport k _ _ <- rules, not (cleared k)]
          pre <- fmap concat . traverse (prereq supportKeys) $ M.findWithDefault [] c (cfPrereqs facts)
          cos' <- traverse coreq rules
          Just (pre, concatMap fst cos', concatMap snd cos')
    prereq _ (AnyCourseOf as) = Just [as]
    prereq supportKeys (RequiresClearance k _ alts)
      | cleared k || k `elem` supportKeys = Just []
      | otherwise = (: []) <$> alts
    coreq r = case r of
      PriorOrConcurrent as -> Just ([CqPriorOrConcurrent as], [])
      RequireSameTerm as -> Just ([CqRequireSameTerm as], [])
      ConditionalSupport k as _
        | cleared k -> Just ([], [])
        | otherwise -> Just ([CqRequireSameTerm as], [])
      UnverifiedBareCoreq as raw -> case scenBareCoreqs scen of
        RejectUnverifiedBareCoreq -> Nothing
        AssumeSameTerm -> Just ([CqRequireSameTerm as], [FromScenario "bare-coreq-same-term" raw])
        AssumePriorOrConcurrent -> Just ([CqPriorOrConcurrent as], [FromScenario "bare-coreq-prior-or-concurrent" raw])

compileOfferings :: CatalogFacts -> Scenario -> Holds -> Set CourseId
                 -> Either CompileError (Map TermId TermOfferingMode, [TermId], [TermId], [Provenance])
compileOfferings facts scen holds plannable = do
  rs <- traverse one (scenHorizon scen)
  Right ( M.fromList [(t, m) | (t, m, _, _) <- rs]
        , [t | (t, _, True, _) <- rs]
        , [t | (t, CourseProjected _, _, _) <- rs]
        , concat [ps | (_, _, _, ps) <- rs] )
  where
    exact = M.fromList [(t, secs) | ExactTermSchedule t secs _ <- cfOfferings facts]
    one (t, season) = case M.lookup t exact of
      Just secs ->
        let keep s = secEligibility s `S.member` scenAllowedStatuses scen
                       && (scenTBAPolicy scen == IgnoreUnresolvedMeetingsAsRelaxation || null (ssUnresolved (secSchedule s)))
            open = M.filter (not . null) (M.map (filter keep) (M.restrictKeys secs plannable))
            (kept, conflicts) = aroundHolds holds t open
            -- a registered section is kept whatever its meetings: one without a published time is as
            -- unchecked as any other, so the model says so the same way
            usedTba = any (not . null . ssUnresolved . secSchedule) (concat (M.elems kept))
        in Right (t, SectionConstrained kept conflicts, usedTba, [])
      Nothing -> case scenOfferingProjection scen of
        ExactSchedulesOnly -> Left (MissingTermSchedule t)
        ProjectBySeason bySeason -> case M.lookup season bySeason of
          Nothing -> Left (MissingHistoricalSnapshot t season)
          Just NothingOffered ->
            let TermId code = t
                prov = FromScenario "no-season-snapshot"
                  (code <> ": no " <> T.pack (show season) <> " schedule snapshot exists, so the term is planned with no offerings")
            in Right (t, CourseProjected M.empty, False, [prov])
          Just (ProjectFrom src) ->
            case [(cs, p) | HistoricalSnapshot src' s cs p <- cfOfferings facts, src' == src, s == season] of
              ((cs, p) : _) ->
                let prov = FromHistoricalTerm src t p
                in Right (t, CourseProjected (M.fromSet (const prov) ((cs `S.intersection` plannable) `S.difference` pinnedSet holds)), False, [prov])
              [] -> Left (MissingHistoricalSnapshot t season)

-- | A structural check that @rel@ admits every feasible plan of @ref@ without raising its completion quarter
-- or attempted units. Necessary, not a proof that either problem matches the catalog; deliberately strict:
-- a retained course's rules must be identical or removed, and a course may be dropped only for slack.
verifyRelaxes :: Problem -> Problem -> Either [Text] ()
verifyRelaxes ref rel = if null errs then Right () else Left errs
  where
    errs = concat
      [ wellFormed "ref" ref, wellFormed "rel" rel
      , ["horizon differs" | probTerms ref /= probTerms rel]
      , ["held courses differ" | M.keysSet (probHeld ref) /= M.keysSet (probHeld rel)]
      , ["committed sections differ" | probCommitted ref /= probCommitted rel]
      , ["slots differ" | slotKeys ref /= slotKeys rel]
      , ["degree floor differs" | probDegreeUnitFloor ref /= probDegreeUnitFloor rel]
      , [ "held course units differ in " <> showT sid
        | ((sid, c), u) <- M.toList (probSlotUnits ref), c `M.member` probHeld ref
        , M.lookup (sid, c) (probSlotUnits rel) /= Just u ]
      , ["slack disabled" | probAllowSlack ref, not (probAllowSlack rel)]
      , ["mutex group added" | g <- probMutexGroups rel, g `notElem` probMutexGroups ref]
      , [ "cap tightened in " <> showT t | t <- probTerms ref
        , M.findWithDefault 0 t (probTermCaps rel) < M.findWithDefault 0 t (probTermCaps ref) ]
      , concatMap retained (S.toList (probPlannable ref `S.intersection` probPlannable rel))
      , concatMap dropped (S.toList (probPlannable ref `S.difference` probPlannable rel))
      , concatMap offering (probTerms ref)
      ]
    showT :: Show a => a -> Text
    showT = T.pack . show
    slotKeys p = M.fromList [ (slotId s, (slotGroup s, slotCodes s, slotMinCourses s, slotMinUnits s, slotDistinctSubjects s, slotExcludedSubjects s))
                            | s <- probSlots p ]
    sameKey f c = M.lookup c (f ref) == M.lookup c (f rel)
    identicalOrRemoved f c = let r = M.findWithDefault [] c (f rel)
                             in null r || S.fromList r == S.fromList (M.findWithDefault [] c (f ref))
    retained c = concat
      [ ["units differ for " <> showT c | not (sameKey probAttemptedUnits c && sameKey probEarnedUnits c && sameKey probDegreeFloorUnits c)]
      , [ "slot units differ for " <> showT c | k@(_, c') <- M.keys (probSlotUnits ref), c' == c
        , M.lookup k (probSlotUnits ref) /= M.lookup k (probSlotUnits rel) ]
      , ["prerequisites changed for " <> showT c | not (identicalOrRemoved probPrereqs c)]
      , ["corequisites changed for " <> showT c | not (identicalOrRemoved probCoreqs c)]
      , [ "enrollment bars tightened for " <> showT c
        | not (M.findWithDefault S.empty c (probEnrollmentBars rel) `S.isSubsetOf` M.findWithDefault S.empty c (probEnrollmentBars ref)) ]
      ]
    depTargets = S.fromList $ concat [NE.toList cl | cls <- M.elems (probPrereqs ref), cl <- cls]
      ++ concat [NE.toList (alts q) | qs <- M.elems (probCoreqs ref), q <- qs]
    alts (CqPriorOrConcurrent as) = as
    alts (CqRequireSameTerm as) = as
    dropped c
      | not (probAllowSlack rel) = ["dropped " <> showT c <> " without slack"]
      | any (S.member c . slotCodes) (probSlots ref) = ["dropped " <> showT c <> ", which a slot can use"]
      | c `S.member` depTargets = ["dropped " <> showT c <> ", which another course depends on"]
      | isJust (probDegreeUnitFloor ref)
      , Just f <- M.lookup c (probDegreeFloorUnits ref), Just a <- M.lookup c (probAttemptedUnits ref), f > a =
          ["dropped " <> showT c <> ", which counts more toward the degree than its quarter load"]
      | otherwise = []
    offering t = case (M.lookup t (probOfferings ref), M.lookup t (probOfferings rel)) of
      (Just (SectionConstrained rs rc), Just (SectionConstrained ls lc)) ->
        let keptCrns = S.fromList [secCrn s | (c, ss) <- M.toList rs, c `S.member` probPlannable rel, s <- ss]
            relCrns c = map secCrn (M.findWithDefault [] c ls)
        in [ "section dropped in " <> showT t | (c, ss) <- M.toList rs, c `S.member` probPlannable rel
           , s <- ss, secCrn s `notElem` relCrns c ]
           ++ [ "conflict added in " <> showT t
              | (a, b) <- S.toList (S.map canonPair lc), a `S.member` keptCrns, b `S.member` keptCrns
              , not ((a, b) `S.member` S.map canonPair rc) ]
      (Just (SectionConstrained rs _), Just (CourseProjected lm)) ->
        [ "course dropped from " <> showT t | c <- M.keys rs, c `S.member` probPlannable rel, not (c `M.member` lm) ]
      (Just (CourseProjected rm), Just (CourseProjected lm)) ->
        [ "course dropped from " <> showT t | c <- M.keys rm, c `S.member` probPlannable rel, not (c `M.member` lm) ]
      (Just (CourseProjected _), Just (SectionConstrained _ _)) -> ["projected term made section-constrained: " <> showT t]
      _ -> []

-- | Disjoint plannable/held sets, unique terms/slots/CRNs, non-negative and complete units, caps, offerings.
wellFormed :: Text -> Problem -> [Text]
wellFormed tag p = map ((tag <> ": ") <>) $ concat
  [ ["plannable and held overlap" | not (S.disjoint (probPlannable p) (M.keysSet (probHeld p)))]
  , ["duplicate term" | length (probTerms p) /= S.size (S.fromList (probTerms p))]
  , ["duplicate slot" | length (probSlots p) /= S.size (S.fromList (map slotId (probSlots p)))]
  , ["negative units" | any (< 0) (M.elems (probAttemptedUnits p) ++ M.elems (probEarnedUnits p) ++ M.elems (probDegreeFloorUnits p) ++ M.elems (probSlotUnits p))]
  , [ "missing units for " <> T.pack (show c) | c <- S.toList (probPlannable p)
    , not (c `M.member` probAttemptedUnits p && c `M.member` probEarnedUnits p)
      || (isJust (probDegreeUnitFloor p) /= (c `M.member` probDegreeFloorUnits p)) ]
  , [ "missing slot units for " <> T.pack (show c) | s <- probSlots p, isJust (slotMinUnits s)
    , c <- S.toList (slotCodes s `S.intersection` (probPlannable p `S.union` M.keysSet (probHeld p)))
    , not ((slotId s, c) `M.member` probSlotUnits p) ]
  , [ "missing or negative cap for " <> T.pack (show t) | t <- probTerms p, maybe True (< 0) (M.lookup t (probTermCaps p)) ]
  , [ "missing offerings for " <> T.pack (show t) | t <- probTerms p, not (t `M.member` probOfferings p) ]
  , [ "duplicate CRN in " <> T.pack (show t) | (t, SectionConstrained m _) <- M.toList (probOfferings p)
    , let crns = map secCrn (concat (M.elems m)), length crns /= S.size (S.fromList crns) ]
  ]
