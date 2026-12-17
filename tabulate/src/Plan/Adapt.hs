{-# LANGUAGE OverloadedStrings #-}
-- | The existing typed sources ('Schedule', 'Requirements', 'Transcript') as 'Plan.Facts', plus diagnostics
-- (docs/degree-planner-design.md §9). Nothing is guessed silently: whatever cannot be classified becomes a
-- diagnostic and the most conservative fact available.
--
-- Decisions recorded here:
--
--  * Course codes are rewritten only through the explicit 'AliasTable'; a rewrite is recorded as 'FromAlias'
--    provenance where the fact carries one and as an 'AliasApplied' diagnostic where it does not.
--  * Variable units (@\"1-3 units\"@) give no 'CourseUnitRecord', only a 'VariableUnits' diagnostic: the lower
--    bound is not a fact, and a course without a unit record stays unplannable until a scenario supplies one.
--    Empty or malformed unit text is handled the same way ('UnparsedUnits'), never as 0.
--  * \"Or equivalent\" adds no alternative and no clearance: equivalence is never assumed.
--  * A comma before \"and\" between \"or\" groups (@ART 45A or 445A, and ART 45B or 445B@) is read as two
--    CNF clauses. Any other mix of \"and\" and \"or\" in one clause, a comma-only list with no conjunction,
--    or prose between two codes is a 'ComplexBooleanPrereq', kept as an unparsed 'RequiresClearance'.
--  * A hedged clause (placement, audition, consent, ...) or one with a prose alternative is a
--    'RequiresClearance' keyed @\"<owner> prerequisite <n>\"@, @n@ counting the @;@-separated clauses from 1. It
--    keeps its course alternatives only when they form one \"or\" list joined to the hedge by \"or\".
--  * 'ConditionalSupport' (\"for students who do not meet the prerequisite ... concurrent enrollment in X\") is
--    keyed to the owner's only 'RequiresClearance' clause. With none or several it gets its own key
--    @\"<owner> conditional support\"@ and an 'UnkeyedConditionalSupport' diagnostic.
--  * Snapshots: caller order is precedence. The first snapshot listing a course supplies all of its catalog
--    facts and diagnostics; later disagreement is a 'SnapshotConflict'. Historical snapshots contribute
--    course sets (courses with a section that is not high-school dual enrollment), never sections.
--  * A section with @\"0 of 0 seats\"@ that neither its name nor its rooms mark as dual enrollment is
--    'ClosedSection' with a 'ZeroCapacitySection' diagnostic: no enrollable seats is known, high school is not.
--    Dual enrollment is decided only by the name suffix or a configured high-school room.
--  * 'SuspectedUnmappedAlias' asks whether an exact snapshot offers the slot code: a historical snapshot can
--    still list a retired code (2025F lists ECON 1A) and would hide exactly the case it is meant to flag.
--  * A slot whose JSON sets @min_units@ is unit-based: 'slotMinUnits' is that figure and 'slotMinCourses' is
--    'Nothing' (its @count@ is only the weighted planner's class estimate). A figure that is not a whole number
--    of half-units is a 'SlotUnitsNotHalfUnits' diagnostic and the slot stays count-based.
--    'SuspectedUnitSlotEncodedAsCount' is left for a label that speaks of units with no @min_units@, and
--    'SuspectedFlattenedMultiAreaSlot' for an \"each area\" label on a slot asking for more than one course:
--    the catalog ingester writes one count-1 slot per area when it can tell the areas apart.
module Plan.Adapt
  ( -- * Configuration
    AdaptConfig (..), defaultAdaptConfig
  , AliasTable, emptyAliases, aliasTable
  , ApplicabilitySource (..), unknownApplicabilitySource
    -- * Inputs and results
  , SnapshotUse (..), ScheduleInput (..), scheduleInput, SlotSource (..), TranscriptInput (..), AssumptionSource (..)
  , AdaptInput (..), Adapted (..), TranscriptRow (..), AdaptedAssumptions (..)
  , AdaptDiagnostic (..), SnapshotField (..), diagnosticName
  , adaptAll
    -- * Pieces
  , adaptSchedules, adaptSection, adaptSlots, adaptTranscripts, adaptAssumptions
  , heldFromTranscript, gradeCounts, isDualEnrollmentSection
    -- * Pure parsers
  , UnitsText (..), parseUnitsText, parseTransferability
  , parsePrereqClauses, parseCoreqRules, parseCreditExclusions
  , classifyGrade, rationalHalfUnits
  ) where

import Data.Char (digitToInt, isAlpha, isAlphaNum, isAsciiUpper, isDigit, isSpace, toLower)
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty (..), nonEmpty)
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (isNothing)
import Data.Ratio (denominator, numerator)
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Plan.Facts
import Plan.Scenario (GradePolicy (..))
import qualified Requirements as R
import qualified Schedule as Sch
import qualified Transcript as Tr

-- Configuration ----------------------------------------------------------------------------------------

-- | Explicit course-code aliases: raw code -> (canonical code, why). Nothing else rewrites a code.
newtype AliasTable = AliasTable (Map Text (CourseId, Text)) deriving (Eq, Show)

emptyAliases :: AliasTable
emptyAliases = AliasTable M.empty

-- | (raw code, canonical code, note).
aliasTable :: [(Text, CourseId, Text)] -> AliasTable
aliasTable xs = AliasTable (M.fromList [(normCode r, (c, n)) | (r, c, n) <- xs])

-- | What a course's earned units count toward a scope. Only an authoritative source should say more than
-- 'unknownApplicabilitySource'.
newtype ApplicabilitySource = ApplicabilitySource
  { applicabilityOf :: CourseId -> HalfUnits -> UnitScope -> ApplicabilityEvidence }

-- | Zero earned units apply as zero; anything else is unknown.
unknownApplicabilitySource :: ApplicabilitySource
unknownApplicabilitySource = ApplicabilitySource $ \(CourseId c) earned _ ->
  if earned == 0
    then KnownApplicable 0 (FromSource "Plan.Adapt" ("zero earned units apply as zero: " <> c))
    else UnknownApplicability ("no authoritative applicability source for " <> c)

data AdaptConfig = AdaptConfig
  { acAliases :: AliasTable
  , acApplicability :: ApplicabilitySource
  , acDegreeScope :: Maybe UnitScope   -- ^ the scope unit records are resolved for; none when 'Nothing'
  , acHighSchoolRooms :: Set Text      -- ^ room codes of high-school dual-enrollment sites
  }

defaultAdaptConfig :: AdaptConfig
defaultAdaptConfig = AdaptConfig emptyAliases unknownApplicabilitySource Nothing S.empty

-- Inputs and results -----------------------------------------------------------------------------------

data SnapshotUse = UseExact | UseHistorical deriving (Eq, Show)

data ScheduleInput = ScheduleInput
  { siTerm :: TermId
  , siSeason :: Season
  , siUse :: SnapshotUse
  , siSource :: FilePath
  , siOfferings :: [Sch.Offering]
  }

-- | A schedule input from a reading of a term. Its provenance names the college's page for a live
-- reading and the snapshot file for a saved one, so a fact traced to its source says which it was.
scheduleInput :: TermId -> Season -> SnapshotUse -> FilePath -> Sch.TermSchedule -> ScheduleInput
scheduleInput term season use file reading = ScheduleInput term season use source (Sch.tsOfferings reading)
  where source = case Sch.tsBasis reading of
          Sch.Live -> "live reading of " ++ Sch.tsSource reading
          Sch.Saved _ -> file

data SlotSource = SlotSource { slotSourcePath :: FilePath, slotSourceSlots :: [R.Slot] }

data TranscriptInput = TranscriptInput { tiSource :: FilePath, tiTranscript :: Tr.Transcript }

data AssumptionSource = AssumptionSource { assumptionPath :: FilePath, assumptionList :: [R.Assumption] }

data AdaptInput = AdaptInput
  { aiSchedules :: [ScheduleInput]     -- ^ in precedence order: the first listing of a course wins
  , aiSlotSources :: [SlotSource]      -- ^ requirements.json and programs/<slug>.json; never goal slots
  , aiTranscripts :: [TranscriptInput]
  , aiAssumptions :: [AssumptionSource]
  }

-- | One transcript row, unfiltered: every grade is kept and classified.
data TranscriptRow = TranscriptRow
  { rowCourse :: CourseId
  , rowTerm :: Text
  , rowTitle :: Text
  , rowGradeText :: Text
  , rowGrade :: TranscriptGradeStatus
  , rowUnits :: Maybe CourseUnitRecord   -- ^ 'Nothing' when a unit figure is not a whole number of half-units
  , rowProvenance :: Provenance
  } deriving (Eq, Show)

data AdaptedAssumptions = AdaptedAssumptions
  { aaHeld :: Map CourseId HeldCourse
  , aaGrants :: [SlotGrant]
  } deriving (Eq, Show)

data Adapted = Adapted
  { adCatalog :: CatalogFacts
  , adSlots :: [RequirementSlot]
  , adTranscript :: [TranscriptRow]
  , adAssumptions :: AdaptedAssumptions
  , adDiagnostics :: [AdaptDiagnostic]
  } deriving (Eq, Show)

data SnapshotField = FieldUnits | FieldPrerequisite | FieldCorequisite | FieldTransferability
  deriving (Eq, Ord, Show)

data AdaptDiagnostic
  = UnparsedUnits CourseId Text Provenance
  | VariableUnits CourseId HalfUnits HalfUnits Provenance
  | UnrecognizedTransferability CourseId Text Provenance
  | PrereqWithoutCourses CourseId ClearanceKey Text
  | ComplexBooleanPrereq CourseId ClearanceKey Text Text            -- ^ clause, why it was not read
  | UnparsedCoreq CourseId Text
  | BareCoreqUnverified CourseId (NonEmpty CourseId) Text
  | UnkeyedConditionalSupport CourseId ClearanceKey Text
  | ExclusionWithoutCourses CourseId Text
  | ZeroCapacitySection CourseId Crn Text
  | UnknownSectionStatus CourseId Crn Text
  | UnparsedSectionDates CourseId Crn
  | SnapshotConflict CourseId SnapshotField TermId TermId Text Text  -- ^ kept term, other term, kept, other
  | SuspectedUnitSlotEncodedAsCount SlotId Text
  | SuspectedFlattenedMultiAreaSlot SlotId Text
  | DuplicateSlotId SlotId Provenance
  | UnrecognizedGrade CourseId Text Provenance
  | UnitsNotHalfUnits CourseId Text Rational Provenance             -- ^ which figure, its value
  | SlotUnitsNotHalfUnits SlotId Rational Provenance                -- ^ a slot's @min_units@
  | SuspectedUnmappedAlias SlotId CourseId CourseId                 -- ^ slot, its unoffered code, the C-numbered course excluding it
  | AliasApplied CourseId CourseId Text Provenance                  -- ^ raw, canonical, note
  deriving (Eq, Show)

-- | The constructor name, for counting diagnostics by kind.
diagnosticName :: AdaptDiagnostic -> Text
diagnosticName = T.takeWhile (/= ' ') . T.pack . show

-- Entry point --------------------------------------------------------------------------------------------

adaptAll :: AdaptConfig -> AdaptInput -> Adapted
adaptAll cfg inp = Adapted catalog slots rows assumptions (schedD ++ slotD ++ unmapped ++ trD ++ asD)
  where
    (catalog, schedD) = adaptSchedules cfg (aiSchedules inp)
    (slots, slotD) = adaptSlots (acAliases cfg) (aiSlotSources inp)
    (rows, trD) = adaptTranscripts cfg (cfUnits catalog) (aiTranscripts inp)
    (assumptions, asD) = adaptAssumptions (acAliases cfg) (aiAssumptions inp)
    exactCodes = S.unions [M.keysSet secs | ExactTermSchedule _ secs _ <- cfOfferings catalog]
    unmapped = nub
      [ SuspectedUnmappedAlias (slotId sl) c (exclSubject e)
      | sl <- slots, c <- S.toList (slotCodes sl), not (c `S.member` exactCodes)
      , e <- cfExclusions catalog, exclTarget e == c, cNumbered (exclSubject e) ]

-- Schedules ------------------------------------------------------------------------------------------------

-- | What one snapshot says about one course.
data CourseEntry = CourseEntry
  { ceTerm :: TermId
  , ceUnits :: Either Text UnitsText
  , ceTransfer :: Transferability
  , cePrereqs :: [PrereqClause]
  , ceCoreqs :: [CoreqRule]
  , ceExclusions :: [(CourseId, Text)]
  , ceProv :: Provenance
  , ceDiags :: [AdaptDiagnostic]
  }

courseEntry :: AdaptConfig -> ScheduleInput -> Sch.Offering -> (CourseId, CourseEntry)
courseEntry cfg inp o = (cid, CourseEntry (siTerm inp) units trans prereqs coreqs excls prov diags)
  where
    tbl = acAliases cfg
    (cid, hit) = aliasLookup tbl (T.pack (Sch.ofId o))
    prov = aliasProv hit (FromSource (siSource inp) (courseText cid))
    unitsRaw = T.pack (Sch.ofUnitsRaw o)
    units = parseUnitsText unitsRaw
    trans = parseTransferability (T.pack (Sch.ofTransferability o))
    (pre0, preD) = parsePrereqClauses cid (T.pack (Sch.ofPrereq o))
    (co0, coD) = parseCoreqRules cid pre0 (T.pack (Sch.ofCoreq o))
    (exA, exAD) = parseCreditExclusions cid (T.pack (Sch.ofAdvisory o))
    (exP, exPD) = parseCreditExclusions cid (T.pack (Sch.ofPrereq o))
    ex0 = exA ++ exP
    prereqs = map (mapClause (reAlias tbl)) pre0
    coreqs = map (mapCoreq (reAlias tbl)) co0
    excls = [(reAlias tbl t, s) | (t, s) <- ex0]
    unitDiags = case units of
      Left _ -> [UnparsedUnits cid unitsRaw prov]
      Right (VariableHalfUnits lo hi) -> [VariableUnits cid lo hi prov]
      Right (FixedHalfUnits _) -> []
    transDiags = [UnrecognizedTransferability cid t prov | TransferOther t <- [trans]]
    ownerAlias = [AliasApplied orig cid note prov | Just (orig, note) <- [hit]]
    referenced = concatMap clauseCodes pre0 ++ concatMap coreqCodes co0 ++ map fst ex0
    diags = unitDiags ++ transDiags ++ preD ++ coD ++ exAD ++ exPD ++ ownerAlias ++ aliasDiags tbl prov referenced

-- | Catalog facts from snapshots in precedence order, with exact snapshots' sections.
adaptSchedules :: AdaptConfig -> [ScheduleInput] -> (CatalogFacts, [AdaptDiagnostic])
adaptSchedules cfg inputs = (facts, concatMap (ceDiags . snd) firsts ++ reverse conflictsRev ++ sectionDiags)
  where
    entries = [courseEntry cfg i o | i <- inputs, o <- siOfferings i]
    (_, firstsRev, conflictsRev) = foldl' step (M.empty, [], []) entries
    firsts = reverse firstsRev
    step (seen, fs, cs) (c, e) = case M.lookup c seen of
      Nothing -> (M.insert c e seen, (c, e) : fs, cs)
      Just kept -> (seen, fs, reverse (conflicts c kept e) ++ cs)
    conflicts c kept e = concat
      [ differ FieldUnits ceUnits, differ FieldPrerequisite cePrereqs
      , differ FieldCorequisite ceCoreqs, differ FieldTransferability ceTransfer ]
      where
        differ :: (Eq a, Show a) => SnapshotField -> (CourseEntry -> a) -> [AdaptDiagnostic]
        differ f g = [SnapshotConflict c f (ceTerm kept) (ceTerm e) (tshow (g kept)) (tshow (g e)) | g kept /= g e]
    offerings = map offering inputs
    sectionDiags = concatMap snd offerings
    facts = CatalogFacts
      { cfUnits = M.fromList
          [ (c, CourseUnitRecord u u (ceTransfer e) (scopedUnits cfg c u))
          | (c, e) <- firsts, Right (FixedHalfUnits u) <- [ceUnits e] ]
      , cfPrereqs = M.fromList [(c, cePrereqs e) | (c, e) <- firsts, not (null (cePrereqs e))]
      , cfCoreqs = M.fromList [(c, ceCoreqs e) | (c, e) <- firsts, not (null (ceCoreqs e))]
      , cfExclusions =
          [ CreditExclusion c t (UnverifiedAdvisory s) (ceProv e) | (c, e) <- firsts, (t, s) <- ceExclusions e, t /= c ]
      , cfOfferings = map fst offerings
      }
    tbl = acAliases cfg
    offering inp = case siUse inp of
      UseExact ->
        let secs = [ (cid, adaptSection cfg prov cid s)
                   | o <- siOfferings inp, let (cid, hit) = aliasLookup tbl (T.pack (Sch.ofId o))
                   , s <- Sch.ofSections o
                   , let prov = aliasProv hit (FromSource (siSource inp) ("CRN " <> T.pack (Sch.secCrn s))) ]
        in ( ExactTermSchedule (siTerm inp) (M.fromListWith (flip (++)) [(c, [f]) | (c, (f, _)) <- secs])
               (FromSource (siSource inp) "exact term schedule")
           , concatMap (snd . snd) secs )
      UseHistorical ->
        ( HistoricalSnapshot (siTerm inp) (siSeason inp)
            (S.fromList [ fst (aliasLookup tbl (T.pack (Sch.ofId o)))
                        | o <- siOfferings inp
                        , any (not . isDualEnrollmentSection (acHighSchoolRooms cfg)) (Sch.ofSections o) ])
            (FromSource (siSource inp) "historical snapshot: which courses ran, not a timetable")
        , [] )

scopedUnits :: AdaptConfig -> CourseId -> HalfUnits -> Map UnitScope ApplicabilityEvidence
scopedUnits cfg c u = maybe M.empty (\sc -> M.singleton sc (applicabilityOf (acApplicability cfg) c u sc)) (acDegreeScope cfg)

-- Sections -------------------------------------------------------------------------------------------------

-- | Dual enrollment by the section's name (last segment ends in @D@, as in @ECON-C2001-63D@) or by a meeting in a
-- configured high-school room. Nothing else, seat counts included, marks a section as dual enrollment.
isDualEnrollmentSection :: Set Text -> Sch.Section -> Bool
isDualEnrollmentSection rooms s =
  "D" `T.isSuffixOf` T.takeWhileEnd (/= '-') (T.strip (T.pack (Sch.secName s)))
    || any ((`S.member` S.map normRoom rooms) . normRoom . T.pack . Sch.mRoom) (Sch.secMeetings s)
  where normRoom = T.toUpper . T.strip

data Row = RowTimed MeetingBlock | RowAsync | RowUnresolved UnresolvedMeeting

-- | One section. Dual enrollment is decided before the status is read.
adaptSection :: AdaptConfig -> Provenance -> CourseId -> Sch.Section -> (SectionFact, [AdaptDiagnostic])
adaptSection cfg prov course s = (SectionFact crn course sched elig prov, eligDiags ++ dateDiags)
  where
    crn = Crn (T.pack (Sch.secCrn s))
    seats = T.strip (T.pack (Sch.secSeats s))
    statusRaw = T.strip (T.pack (Sch.secStatus s))
    (elig, eligDiags)
      | isDualEnrollmentSection (acHighSchoolRooms cfg) s = (DualEnrollmentHS, [])
      | "0 of 0 seats" `T.isPrefixOf` seats = (ClosedSection, [ZeroCapacitySection course crn seats])
      | otherwise = case asciiLower statusRaw of
          "open" -> (OpenSection, [])
          "waitlist" -> (WaitlistSection, [])
          "closed" -> (ClosedSection, [])
          _ -> (ClosedSection, [UnknownSectionStatus course crn statusRaw])
    (start, end) = Sch.secDates s
    dates = DateRange start end
    dateDiags = [UnparsedSectionDates course crn | (start, end) == (0, 99999999)]
    modalityRaw = T.pack (Sch.secModality s)
    modality = parseModality modalityRaw
    corroborated = modality `elem` [FullyOnlineAsync, FullyOnlineSyncAndAsync, HybridInPersonWithAsyncOnline, OnlineInPersonExams]
    meetings = Sch.secMeetings s
    rows = map row meetings
    row m = case (Sch.mTime m, Sch.mDays m) of
      (Just (a, b), ds@(_ : _)) -> RowTimed (MeetingBlock dates (S.fromList (map day ds)) a b)
      (Just _, []) -> unresolved "a clock time without weekdays"
      (Nothing, _ : _) -> unresolved "weekdays without a clock time"
      (Nothing, [])
        | not tba -> unresolved "meeting time not parsed"
        | online && corroborated -> RowAsync
        | online -> unresolved ("online TBA row not corroborated as asynchronous by modality \"" <> modalityRaw <> "\"")
        | otherwise -> unresolved "TBA row that is not online"
      where
        room = T.strip (T.pack (Sch.mRoom m))
        online = asciiLower room == "online"
        tba = "TBA" `T.isInfixOf` T.pack (Sch.mRaw m)
        unresolved why = RowUnresolved (UnresolvedMeeting room (T.pack (Sch.mType m)) (T.pack (Sch.mRaw m)) why)
    fullyAsyncEmpty = null meetings && modality == FullyOnlineAsync
    sched = SectionSchedule
      { ssModality = modality
      , ssTimedMeetings = [b | RowTimed b <- rows]
      , ssVerifiedAsync = or [True | RowAsync <- rows] || fullyAsyncEmpty
      , ssUnresolved =
          [u | RowUnresolved u <- rows]
            ++ [ UnresolvedMeeting "" "" "" ("no meetings listed under modality \"" <> modalityRaw <> "\"")
               | null meetings, not fullyAsyncEmpty ]
            ++ [UnresolvedMeeting "" "Exam" "" "in-person exams at unpublished times" | modality == OnlineInPersonExams]
      }

day :: Sch.Day -> DayOfWeek
day d = case d of
  Sch.Mon -> Mon
  Sch.Tue -> Tue
  Sch.Wed -> Wed
  Sch.Thu -> Thu
  Sch.Fri -> Fri
  Sch.Sat -> Sat
  Sch.Sun -> Sun

-- Slots ------------------------------------------------------------------------------------------------------

-- | Requirement slots as 'Planner' reads them: group @major@ is 'Major', id @5-lab@ is 'LabGE', anything else
-- is 'GE'. A repeated slot id keeps its first definition.
adaptSlots :: AliasTable -> [SlotSource] -> ([RequirementSlot], [AdaptDiagnostic])
adaptSlots tbl sources = (reverse keptRev, concat (reverse diagsRev))
  where
    (_, keptRev, diagsRev) = foldl' step (S.empty, [], []) [(slotSourcePath src, s) | src <- sources, s <- slotSourceSlots src]
    step (seen, ks, ds) (path, s)
      | sid `S.member` seen = (seen, ks, [DuplicateSlotId sid prov] : ds)
      | otherwise = (S.insert sid seen, slot : ks, (labelDiags ++ aliasDiags tbl prov raws) : ds)
      where
        sid = SlotId (T.pack (R.slId s))
        label = T.pack (R.slLabel s)
        prov = FromSource path ("slot " <> T.pack (R.slId s))
        raws = map (CourseId . normCode . T.pack) (R.slCodes s)
        grp | R.slGroup s == "major" = Major
            | R.slId s == "5-lab" = LabGE
            | otherwise = GE
        minUnits = R.slMinUnits s >>= rationalHalfUnits
        slot = RequirementSlot
          { slotId = sid, slotLabel = label, slotGroup = grp
          , slotCodes = S.fromList (map (reAlias tbl) raws)
          , slotMinCourses = case R.slMinCourses s of
              Just n -> Just n
              Nothing -> maybe (Just (R.slCount s)) (const Nothing) minUnits
          , slotMinUnits = minUnits
          , slotDistinctSubjects = R.slDistinct s, slotExcludedSubjects = S.empty
          , slotProvenance = prov }
        lowerLabel = asciiLower label
        labelWords = map (T.filter isAlpha) (T.words lowerLabel)
        labelDiags =
          [SlotUnitsNotHalfUnits sid u prov | Just u <- [R.slMinUnits s], isNothing minUnits]
            ++ [SuspectedUnitSlotEncodedAsCount sid label | isNothing (R.slMinUnits s), any (`elem` ["unit", "units"]) labelWords]
            ++ [SuspectedFlattenedMultiAreaSlot sid label | R.slCount s > 1, "each area" `T.isInfixOf` lowerLabel]

-- Transcripts --------------------------------------------------------------------------------------------------

-- | Every row of every transcript, whatever its grade. Transferability comes from the catalog when it lists the
-- course; units come from the transcript.
adaptTranscripts :: AdaptConfig -> Map CourseId CourseUnitRecord -> [TranscriptInput] -> ([TranscriptRow], [AdaptDiagnostic])
adaptTranscripts cfg catalogUnits inputs = (map fst rows, concatMap snd rows)
  where
    tbl = acAliases cfg
    rows = [row (tiSource i) (T.pack (Tr.tName t)) c | i <- inputs, t <- Tr.trTerms (tiTranscript i), c <- Tr.tCourses t]
    row path termName c = (TranscriptRow cid termName (T.pack (Tr.cTitle c)) gradeRaw grade units prov, diags)
      where
        (cid, hit) = aliasLookup tbl (T.pack (Tr.cSubject c) <> " " <> T.pack (Tr.cNumber c))
        prov = aliasProv hit (FromSource path (termName <> ": " <> courseText cid))
        gradeRaw = T.pack (Tr.cGrade c)
        grade = classifyGrade gradeRaw
        att = rationalHalfUnits (Tr.cAttempted c)
        earned = rationalHalfUnits (Tr.cEarned c)
        trans = maybe TransferMissing curTransferability (M.lookup cid catalogUnits)
        units = (\a e -> CourseUnitRecord a e trans (scopedUnits cfg cid e)) <$> att <*> earned
        diags =
          [UnrecognizedGrade cid gradeRaw prov | GradeUnrecognized _ <- [grade]]
            ++ [UnitsNotHalfUnits cid "attempted" (Tr.cAttempted c) prov | isNothing att]
            ++ [UnitsNotHalfUnits cid "earned" (Tr.cEarned c) prov | isNothing earned]
            ++ [AliasApplied orig cid note prov | Just (orig, note) <- [hit]]

-- | The rows the grade policy counts as held; a passing letter always counts. The first counted row of a
-- course wins.
heldFromTranscript :: GradePolicy -> [TranscriptRow] -> Map CourseId HeldCourse
heldFromTranscript policy rows =
  M.fromListWith (\_ old -> old) [(rowCourse r, HeldCourse (rowUnits r) (rowProvenance r)) | r <- rows, gradeCounts policy (rowGrade r)]

-- | Whether the grade policy counts a transcript grade as completing the course.
gradeCounts :: GradePolicy -> TranscriptGradeStatus -> Bool
gradeCounts policy g = case g of
  GradePassingLetter _ -> True
  GradePassCredit _ -> countPassCredit policy
  GradeInProgress -> countInProgress policy
  GradeDLike _ -> countDGrades policy
  GradeNonPassing _ -> False
  GradeUnrecognized _ -> False

-- Assumptions ----------------------------------------------------------------------------------------------------

-- | @equivalent_to@ becomes held courses with no units, @grants_slots@ becomes slot grants, both 'FromScenario'.
-- Whether an assumption applies (say, only when the UCSC course was passed) is the caller's choice.
adaptAssumptions :: AliasTable -> [AssumptionSource] -> (AdaptedAssumptions, [AdaptDiagnostic])
adaptAssumptions tbl sources = (AdaptedAssumptions (M.fromListWith (\_ old -> old) (map fst held)) grants, concatMap snd held)
  where
    each = [(assumptionPath src, a) | src <- sources, a <- assumptionList src]
    prov path a = FromScenario "ucsc-assumption"
      (T.pack (R.asUcsc a) <> " (" <> T.pack path <> ")" <> if null (R.asNote a) then "" else ": " <> T.pack (R.asNote a))
    held =
      [ ((cid, HeldCourse Nothing (aliasProv hit p)), [AliasApplied orig cid note p | Just (orig, note) <- [hit]])
      | (path, a) <- each, let p = prov path a, e <- R.asEquivalent a, let (cid, hit) = aliasLookup tbl (T.pack e) ]
    grants =
      [ SlotGrant (SlotId sl) n Nothing (prov path a) (T.pack (R.asUcsc a))
      | (path, a) <- each, (sl, n) <- M.toList (M.fromListWith (+) [(T.pack x, 1 :: Int) | x <- R.asSlots a]) ]

-- Units, transferability, grades ----------------------------------------------------------------------------------

data UnitsText = FixedHalfUnits HalfUnits | VariableHalfUnits HalfUnits HalfUnits
  deriving (Eq, Show)

-- | @\"5 units\"@, @\"4.5 units\"@, @\"1 unit\"@, @\"0 units\"@, @\"1-3 units\"@. Anything else, including empty text,
-- is an error, never 0.
parseUnitsText :: Text -> Either Text UnitsText
parseUnitsText raw = case T.words (asciiLower (T.replace " - " "-" (T.strip raw))) of
  [n, u] | u `elem` ["unit", "units"] -> case T.splitOn "-" n of
    [a] -> FixedHalfUnits <$> half a
    [a, b] -> do
      lo <- half a
      hi <- half b
      if lo < hi then Right (VariableHalfUnits lo hi) else Left ("not an increasing unit range: " <> tshow raw)
    _ -> bad
  _ -> bad
  where
    bad = Left ("not a unit count: " <> tshow raw)
    half t = maybe bad (Right . HalfUnits) (readHalf t)

-- | A non-negative decimal that is a whole number of half-units, in half-units.
readHalf :: Text -> Maybe Int
readHalf t = case T.splitOn "." t of
  [w] | digits w -> Just (2 * int w)
  [w, f] | digits w, digits f -> case T.dropWhileEnd (== '0') f of
    "" -> Just (2 * int w)
    "5" -> Just (2 * int w + 1)
    _ -> Nothing
  _ -> Nothing
  where
    digits x = not (T.null x) && T.all isDigit x
    int = T.foldl' (\acc c -> acc * 10 + digitToInt c) 0

parseTransferability :: Text -> Transferability
parseTransferability raw = case asciiLower (T.strip raw) of
  "both" -> TransferBoth
  "csu" -> TransferCSU
  "none" -> TransferNone
  "pending" -> TransferPending
  "" -> TransferMissing
  _ -> TransferOther raw

classifyGrade :: Text -> TranscriptGradeStatus
classifyGrade raw
  | g `elem` ["A+", "A", "A-", "B+", "B", "B-", "C+", "C", "C-"] = GradePassingLetter g
  | g `elem` ["P", "CR"] = GradePassCredit g
  | g == "IP" = GradeInProgress
  | g `elem` ["D+", "D", "D-"] = GradeDLike g
  | g `elem` ["F", "NP", "NC", "W", "EW", "FW", "MW", "I", "INC"] = GradeNonPassing g
  | otherwise = GradeUnrecognized raw
  where g = T.toUpper (T.strip raw)

-- | An exact, non-negative number of half-units.
rationalHalfUnits :: Rational -> Maybe HalfUnits
rationalHalfUnits r
  | r >= 0, denominator doubled == 1 = Just (HalfUnits (fromInteger (numerator doubled)))
  | otherwise = Nothing
  where doubled = r * 2

-- Prerequisites, corequisites, exclusions ---------------------------------------------------------------------------

-- | CNF clauses from a prerequisite text; see the module header for the reading rules.
parsePrereqClauses :: CourseId -> Text -> ([PrereqClause], [AdaptDiagnostic])
parsePrereqClauses owner@(CourseId o) raw = (concatMap fst results, concatMap snd results)
  where
    segs = zip [1 :: Int ..] (clauseTexts (stripPrereqLabel (T.strip raw)))
    results = [clause i s | (i, s) <- segs, not (exclusionPhrase `T.isInfixOf` asciiLower s)]
    clause i s
      | null (anRefs a) = ([RequiresClearance key s Nothing], [PrereqWithoutCourses owner key s])
      | anHedged a = case anShape a of
          Right [alts] | anOutsideOr a -> ([RequiresClearance key s (Just alts)], [])
          Right _ -> unparsed "a hedge whose relation to the course list is not a plain \"or\""
          Left why -> unparsed why
      | otherwise = case anShape a of
          Right cls -> (map AnyCourseOf cls, [])
          Left why -> unparsed why
      where
        a = analyse s
        key = ClearanceKey (o <> " prerequisite " <> tshow i)
        unparsed why = ([RequiresClearance key s Nothing], [ComplexBooleanPrereq owner key s why])

stripPrereqLabel :: Text -> Text
stripPrereqLabel t = case [r | l <- ["prerequisites:", "prerequisite(s):", "prerequisite:"], Just r <- [stripPrefixCI l t]] of
  r : _ -> T.strip r
  [] -> t

clauseTexts :: Text -> [Text]
clauseTexts = filter (not . T.null) . map (T.strip . T.dropWhileEnd (== '.') . T.strip) . T.splitOn ";"

-- | Corequisite rules. The owner's prerequisite clauses are needed to key a 'ConditionalSupport'.
-- Never 'RequireSameTerm': no text here is an authoritative same-term rule.
parseCoreqRules :: CourseId -> [PrereqClause] -> Text -> ([CoreqRule], [AdaptDiagnostic])
parseCoreqRules owner@(CourseId o) prereqs raw
  | T.null body = ([], [])
  | Just rest <- stripPrefixCI "completion of or concurrent enrollment in" body = combine (map priorOrConcurrent (clauseTexts rest))
  | "do not meet the prerequisite" `T.isInfixOf` lower = conditional
  | otherwise = combine (map bare (clauseTexts body))
  where
    body = T.strip raw
    lower = asciiLower body
    combine rs = (concatMap fst rs, concatMap snd rs)
    unparsed a = (maybe [] (\rs -> [UnverifiedBareCoreq rs body]) (nonEmpty (nub (anRefs a))), [UnparsedCoreq owner body])
    priorOrConcurrent s = let a = analyse s in case anShape a of
      Right cls@(_ : _) | not (anHedged a) -> (map PriorOrConcurrent cls, [])
      _ -> unparsed a
    bare s = let a = analyse s in case anShape a of
      Right cls@(_ : _) | not (anHedged a), anBare a ->
        ([UnverifiedBareCoreq alts body | alts <- cls], [BareCoreqUnverified owner alts body | alts <- cls])
      _ -> unparsed a
    marker = "concurrent enrollment in"
    conditional = case T.breakOn marker lower of
      (pre, m) | not (T.null m) ->
        let a = analyse (T.drop (T.length pre + T.length marker) body)
        in case anShape a of
          Right [alts] | not (anHedged a) -> let (k, ds) = supportKey in ([ConditionalSupport k alts body], ds)
          _ -> unparsed a
      _ -> unparsed (analyse body)
    supportKey = case [k | RequiresClearance k _ _ <- prereqs] of
      [k] -> (k, [])
      _ -> let k = ClearanceKey (o <> " conditional support") in (k, [UnkeyedConditionalSupport owner k body])

exclusionPhrase :: Text
exclusionPhrase = "not open to students with credit in"

-- | Targets of every \"not open to students with credit in X\" in a text, each with its sentence. Directed: the
-- owner may not be taken by someone holding a target.
parseCreditExclusions :: CourseId -> Text -> ([(CourseId, Text)], [AdaptDiagnostic])
parseCreditExclusions owner = go
  where
    go t = case T.breakOn exclusionPhrase (asciiLower t) of
      (pre, m) | not (T.null m) ->
        let fromPhrase = T.drop (T.length pre) t
            listText = T.takeWhile (`notElem` (".;" :: String)) (T.drop (T.length exclusionPhrase) fromPhrase)
            used = T.length exclusionPhrase + T.length listText
            sentence = T.strip (T.take used fromPhrase)
            targets = filter (/= owner) (nub (anRefs (analyse listText)))
            (more, ds) = go (T.drop used fromPhrase)
        in if null targets
             then (more, ExclusionWithoutCourses owner sentence : ds)
             else ([(c, sentence) | c <- targets] ++ more, ds)
      _ -> ([], [])

-- Clause analysis ----------------------------------------------------------------------------------------------------

data Tok = TWord Text | TPunct Char

tokenize :: Text -> [Tok]
tokenize t = case T.uncons t of
  Nothing -> []
  Just (c, rest)
    | isSpace c -> tokenize rest
    | isPunct c -> TPunct c : tokenize rest
    | otherwise -> let (w, rest') = T.break (\x -> isSpace x || isPunct x) t in TWord w : tokenize rest'
  where isPunct x = x `elem` (",;/&():." :: String)

data Conn = COr | CAnd | CComma deriving (Eq, Show)

data Item = IRef CourseId | IConn Conn | INeutral | IProse Text deriving (Eq, Show)

data RawItem = RRef Text Text | RNum Text | RConn Conn | RNeutral | RProse Text

isSubjectWord :: Text -> Bool
isSubjectWord w = not (T.null w) && T.all isAsciiUpper w && w `notElem` ["OR", "AND"]

-- | A course number: @1A@, @56N@, @C1000H@.
isNumberWord :: Text -> Bool
isNumberWord w = case T.uncons w of
  Just (c, r)
    | isDigit c -> T.all upperAlnum r
    | c == 'C', Just (d, _) <- T.uncons r, isDigit d -> T.all upperAlnum r
  _ -> False
  where upperAlnum x = isDigit x || isAsciiUpper x

-- | Codes with their own subject, bare numbers, connectors and prose. @C-ID <SUBJ> <NUM>@ descriptors are dropped
-- first, so @C-ID ENGL 100@ never becomes @ENGL 100@.
rawItems :: [Tok] -> [RawItem]
rawItems toks = case toks of
  [] -> []
  TWord "C-ID" : rest -> rawItems (skipCid rest)
  TWord w : rest
    | isSubjectWord w, (ws, TWord n : rest') <- spanSubject toks, isNumberWord n -> RRef (T.unwords ws) n : rawItems rest'
    | isNumberWord w -> RNum w : rawItems rest
    | asciiLower w == "or" -> RConn COr : rawItems rest
    | asciiLower w == "and" -> RConn CAnd : rawItems rest
    | otherwise -> RProse w : rawItems rest
  TPunct c : rest -> punct c : rawItems rest
  where
    punct c = case c of
      ',' -> RConn CComma
      '&' -> RConn CAnd
      '/' -> RConn COr
      '(' -> RNeutral
      ')' -> RNeutral
      _ -> RProse (T.singleton c)
    subjTok (TWord x) = isSubjectWord x
    subjTok (TPunct _) = False
    spanSubject ts = let (a, b) = span subjTok ts in ([x | TWord x <- a], b)
    skipCid ts = case dropWhile subjTok ts of
      TWord n : r | isNumberWord n -> r
      r -> r

-- | A bare number inherits the last subject when only connectors separate it from the previous code
-- (@ART 45A and 45B@, @BIOL 40A, 40B and 40C@); after prose it is prose.
inherit :: [RawItem] -> [Item]
inherit = go Nothing False
  where
    go _ _ [] = []
    go _ _ (RRef s n : r) = IRef (CourseId (s <> " " <> n)) : go (Just s) True r
    go subj ok (RNum n : r) = case subj of
      Just s | ok -> IRef (CourseId (s <> " " <> n)) : go subj True r
      _ -> IProse n : go subj False r
    go subj ok (RConn c : r) = IConn c : go subj ok r
    go subj ok (RNeutral : r) = INeutral : go subj ok r
    go subj _ (RProse w : r) = IProse w : go subj False r

data Gap = GOr | GCommaOr | GAnd | GCommaAnd | GComma | GMixed | GProse deriving Eq

gapOf :: [Item] -> Gap
gapOf is
  | any isProse is || null conns = GProse
  | COr `elem` conns && CAnd `elem` conns = GMixed
  | COr `elem` conns = if CComma `elem` conns then GCommaOr else GOr
  | CAnd `elem` conns = if CComma `elem` conns then GCommaAnd else GAnd
  | otherwise = GComma
  where
    conns = [c | IConn c <- is]
    isProse (IProse _) = True
    isProse _ = False

data Analysis = Analysis
  { anRefs :: [CourseId]
  , anShape :: Either Text [NonEmpty CourseId]   -- ^ the CNF the codes spell, or why it cannot be read
  , anHedged :: Bool                              -- ^ a hedge word or a prose alternative
  , anOutsideOr :: Bool                           -- ^ an "or" outside the course list, joining it to prose
  , anBare :: Bool                                -- ^ nothing but codes, connectors and punctuation
  }

analyse :: Text -> Analysis
analyse s = Analysis refs shape hedged (IConn COr `elem` outside) (all punctOnly outside)
  where
    is = inherit (rawItems (tokenize s))
    (pre, rest) = break isRef is
    withAfter = go rest
      where
        go (IRef c : r) = let (after, more) = break isRef r in (c, after) : go more
        go _ = []
    refs = map fst withAfter
    afters = map snd withAfter
    gaps = map gapOf (zipWith const afters (drop 1 afters))
    post = case reverse afters of
      a : _ -> a
      [] -> []
    outside = pre ++ post
    lower = asciiLower s
    hedged = any (`T.isInfixOf` lower) hedgeWords || proseAlternative outside
    shape = cnfOf ("one of" `T.isInfixOf` lower) post refs gaps
    isRef (IRef _) = True
    isRef _ = False
    punctOnly (IProse w) = not (T.any isAlphaNum w)
    punctOnly _ = True

hedgeWords :: [Text]
hedgeWords =
  [ "placement", "audition", "consent", "permission", "proficien", "eligib", "instructor", "multiple measures"
  , "assessment", "license", "licensure", "certificat", "algebra", "approval", "satisfactory score", "demonstrat"
  , "level of" ]

-- | An "or" followed by prose other than "equivalent": @R T 62A or current certification@.
proseAlternative :: [Item] -> Bool
proseAlternative xs = case xs of
  [] -> False
  IConn COr : r -> case dropWhile (== INeutral) r of
    IProse w : _ | asciiLower w /= "equivalent", T.any isAlpha w -> True
    _ -> proseAlternative r
  _ : r -> proseAlternative r

cnfOf :: Bool -> [Item] -> [CourseId] -> [Gap] -> Either Text [NonEmpty CourseId]
cnfOf oneOf post refs gaps = case refs of
  [] -> Right []
  r : rs
    | any (`elem` [GProse, GMixed]) gaps -> Left "prose or \"and/or\" between course codes"
    | null gaps -> Right [r :| []]
    | all (== GComma) gaps -> case firstConn of
        Just COr -> anyOf
        Just CAnd -> allOf
        _ | oneOf -> anyOf
          | otherwise -> Left "a comma-separated list with no \"and\" or \"or\""
    | all (`elem` [GOr, GCommaOr, GComma]) gaps -> anyOf
    | all (`elem` [GAnd, GCommaAnd, GComma]) gaps -> allOf
    | otherwise -> map NE.nub <$> groups (r :| []) (zip gaps rs) []
    where
      anyOf = Right [NE.nub (r :| rs)]
      allOf = Right [c :| [] | c <- nub refs]
  where
    firstConn = case dropWhile (`elem` [INeutral, IConn CComma]) post of
      IConn c : _ -> Just c
      _ -> Nothing
    groups cur [] acc = Right (reverse (cur : acc))
    groups cur ((g, x) : more) acc
      | g == GCommaAnd = groups (x :| []) more (cur : acc)
      | g `elem` [GOr, GCommaOr] = groups (cur <> (x :| [])) more acc
      | otherwise = Left "\"and\" and \"or\" mixed without a comma grouping them"

-- Helpers -------------------------------------------------------------------------------------------------------------

asciiLower :: Text -> Text
asciiLower = T.map (\c -> if isAsciiUpper c then toLower c else c)

stripPrefixCI :: Text -> Text -> Maybe Text
stripPrefixCI p t
  | asciiLower (T.take (T.length p) t) == p = Just (T.drop (T.length p) t)
  | otherwise = Nothing

tshow :: Show a => a -> Text
tshow = T.pack . show

normCode :: Text -> Text
normCode = T.unwords . T.words

courseText :: CourseId -> Text
courseText (CourseId t) = t

-- | The canonical code, and the (raw code, note) of the alias that produced it.
aliasLookup :: AliasTable -> Text -> (CourseId, Maybe (CourseId, Text))
aliasLookup (AliasTable m) raw = case M.lookup k m of
  Just (c, note) -> (c, Just (CourseId k, note))
  Nothing -> (CourseId k, Nothing)
  where k = normCode raw

reAlias :: AliasTable -> CourseId -> CourseId
reAlias tbl (CourseId t) = fst (aliasLookup tbl t)

aliasProv :: Maybe (CourseId, Text) -> Provenance -> Provenance
aliasProv hit p = maybe p (\(orig, note) -> FromAlias note orig p) hit

aliasDiags :: AliasTable -> Provenance -> [CourseId] -> [AdaptDiagnostic]
aliasDiags tbl prov cs =
  [AliasApplied c canon note prov | c@(CourseId t) <- nub cs, (canon, Just (_, note)) <- [aliasLookup tbl t]]

mapClause :: (CourseId -> CourseId) -> PrereqClause -> PrereqClause
mapClause f (AnyCourseOf as) = AnyCourseOf (NE.map f as)
mapClause f (RequiresClearance k t as) = RequiresClearance k t (NE.map f <$> as)

mapCoreq :: (CourseId -> CourseId) -> CoreqRule -> CoreqRule
mapCoreq f r = case r of
  PriorOrConcurrent as -> PriorOrConcurrent (NE.map f as)
  RequireSameTerm as -> RequireSameTerm (NE.map f as)
  UnverifiedBareCoreq as t -> UnverifiedBareCoreq (NE.map f as) t
  ConditionalSupport k as t -> ConditionalSupport k (NE.map f as) t

clauseCodes :: PrereqClause -> [CourseId]
clauseCodes (AnyCourseOf as) = NE.toList as
clauseCodes (RequiresClearance _ _ as) = maybe [] NE.toList as

coreqCodes :: CoreqRule -> [CourseId]
coreqCodes r = case r of
  PriorOrConcurrent as -> NE.toList as
  RequireSameTerm as -> NE.toList as
  UnverifiedBareCoreq as _ -> NE.toList as
  ConditionalSupport _ as _ -> NE.toList as

-- | Is the course number C-numbered (@ECON C2002@)?
cNumbered :: CourseId -> Bool
cNumbered (CourseId t) = case reverse (T.words t) of
  n : _ | Just ('C', r) <- T.uncons n, Just (d, _) <- T.uncons r -> isDigit d
  _ -> False
