{-# LANGUAGE OverloadedStrings #-}
-- | @plan-min@: plan from local files. The command-line contract lives in "Plan.CLI"; this module does
-- the file loading, adaptation and output.
module Main (main) where

import Control.Monad (forM, when)
import Data.Aeson (Value (..), encode, object, (.=))
import qualified Data.Aeson.Key as K
import qualified Data.ByteString.Lazy.Char8 as BL
import Data.Either (isRight)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes, isJust)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (doesFileExist, findExecutable)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import Capacity (Capacity (..), defaultRules, estimateCapacity, loads)
import Plan.Adapt
import Plan.CLI
import Plan.Facts
import Plan.IR
import Plan.Scenario
import Plan.DegreeFigures (Basis (..), Figure (..))
import Plan.Session
import Plan.Solve (CbcConfig (..), HighsConfig (..), LpSolveConfig (..), SolverEngine (..), buildModel, modelSize)
import qualified Programs as P
import Requirements (Slot (..), loadAssumptions, loadSlots)
import qualified Schedule as Sch
import qualified Transcript as Tr

main :: IO ()
main = do
  args <- getArgs
  case parseOpts args of
    Left err -> failWith err
    Right opts -> case validateOpts opts of
      Left err -> failWith err
      Right ()
        | oHelp opts -> putStr usage
        | oListPrograms opts -> listProgramsText (oDataDir opts) >>= TIO.putStrLn
        | otherwise -> run opts
  where
    failWith err = hPutStrLn stderr (err ++ "\n\n" ++ usage) >> exitFailure

die :: String -> IO a
die msg = hPutStrLn stderr msg >> exitFailure

run :: Opts -> IO ()
run opts = do
  when (isJust (oTimeBudget opts) || isJust (oSolverTimeLimit opts)) $ do
    found <- findExecutable "timeout"
    case found of
      Nothing -> die "--time-budget/--solver-time-limit need GNU timeout on PATH to kill a solver child"
      Just _ -> pure ()
  requirementsPath <- pathOr "--requirements" (oRequirements opts) (fmap (++ "/requirements.json") (oFixture opts))
  transcriptPath <- pathOr "--transcript" (oTranscript opts) (fmap (++ "/foothill.pesc.xml") (oFixture opts))
  assumptionsPath <- case oAssumptions opts of
    Just p -> pure (Just p)
    Nothing -> case oFixture opts of
      Just dir -> do
        let p = dir ++ "/ucsc-assumptions.toml"
        there <- doesFileExist p
        pure (if there then Just p else Nothing)
      Nothing -> pure Nothing
  programPath <- case oProgramFile opts of
    Just p -> pure p
    Nothing -> case oProgram opts of
      Just slug -> pure (P.programsDir (oDataDir opts) ++ "/" ++ slug ++ ".json")
      Nothing -> die "--program SLUG or --program-file FILE is required"

  requirementSlots <- loadSlots requirementsPath
  programSlots <- loadSlots programPath
  xml <- readFile transcriptPath
  transcript <- either (\e -> die ("transcript: " ++ e)) pure (Tr.parseTranscript xml)
  assumptions <- case assumptionsPath of
    Nothing -> pure []
    Just p -> loadAssumptions p

  explicitSchedules <- mapM (resolveSchedule (oDataDir opts)) (oSchedules opts)
  let givenTerms = [t | (t, _, _, _) <- explicitSchedules]
  horizon <- case oTerms opts of
    [] -> case [HorizonTerm t se True | (t, se, UseExact, _) <- explicitSchedules] of
      [] -> die "--term TERM:SEASON is required (and no exact schedule was given)"
      hs -> pure hs
    hs -> pure hs
  autos <- forM horizon $ \h ->
    let t = htTerm h
        se = htSeason h
    in if not (htExact h) || t `elem` givenTerms
         then pure Nothing
         else do
           let p = oDataDir opts ++ "/schedule-" ++ T.unpack (unTerm t) ++ ".json"
           there <- doesFileExist p
           pure (if there then Just (t, se, UseExact, p) else Nothing)
  let schedules = explicitSchedules ++ catMaybes autos
  scheduleInputs <- forM schedules $ \(t, se, use, p) ->
    ScheduleInput t se use p <$> Sch.loadSchedule p

  -- None of these are facts of graduation; they are used only to describe the adapter/output.
  let adaptCfg0 = defaultAdaptConfig
      geSlots = filter ((/= "major") . slGroup) requirementSlots
      assumptionSources = maybe [] (\p -> [AssumptionSource p assumptions]) assumptionsPath
      adaptInput = AdaptInput scheduleInputs
        [SlotSource requirementsPath geSlots, SlotSource programPath programSlots]
        [TranscriptInput transcriptPath transcript]
        assumptionSources
      adapted0 = applyGrantAliases (oGrantAliases opts) (adaptAll adaptCfg0 adaptInput)

  if oListClearances opts
    then TIO.putStrLn (renderClearanceList (adCatalog adapted0))
    else do
      let clearanceMap = clearancesFromOpts opts
          clearanceKeys' = map fst (oClearances opts)
      case validateClearanceKeys (adCatalog adapted0) clearanceKeys' of
        Left err -> die err
        Right () -> pure ()

      floorUnits <- requireJust "--degree-floor" (oDegreeFloor opts)
      scopeText <- requireJust "--degree-scope" (oDegreeScopeText opts)
      qualifyingUnits <- requireJust "--qualifying-earned" (oQualifyingEarned opts)
      floorHalf <- halfUnits "--degree-floor" floorUnits
      qualifyingHalf <- halfUnits "--qualifying-earned" qualifyingUnits
      let floorAndScope = Just (floorHalf, ScopeDegreeFloor scopeText)
          adaptCfg = adaptCfg0 { acDegreeScope = snd <$> floorAndScope }
          adapted = applyGrantAliases (oGrantAliases opts) (adaptAll adaptCfg adaptInput)

      (capSource, capLine) <- case oUnitCap opts of
        Just u -> do
          h <- halfUnits "--unit-cap" u
          pure ( ExplicitTermCap h (FromScenario "explicit-unit-cap"
                   ("stated on the command line: " <> renderUnits h <> " units per term"))
               , "cap: " <> renderUnits h <> " units per term (explicit --unit-cap)" )
        Nothing -> do
          let capacity = estimateCapacity defaultRules (loads transcript)
          pure (FromCapacityHeuristic capacity, capacityLine capacity)

      let applicability =
            if oAssumeTransferable opts
              then transferableCountsPolicy (snd <$> floorAndScope) (adCatalog adapted)
              else FailOnUnknown
          electives =
            if oSlack opts
              then RelaxedElectiveSlack (RefConcretePool S.empty (FromScenario "unnamed-elective-slack"
                "the request allows unnamed free-elective units in place of courses; a modeled relaxation of the same scenario with no extra electives, a bound only where the claim line says it was verified"))
              else NoExtraElectives
          histories = [(t, se) | (t, se, UseHistorical, _) <- schedules]
          projection = case histories of
            [] -> ExactSchedulesOnly
            _ -> ProjectBySeason (M.fromList [(se, ProjectFrom t) | (t, se) <- histories])
          solverConfig = LpSolveConfig (oSolverCommand opts) (oSolverTimeLimit opts)
          engine = case oEngine opts of
            EngineLpSolveChoice -> EngineLpSolve solverConfig
            EngineCbcChoice -> EngineCbc (CbcConfig (oCbcCommand opts) (oSolverTimeLimit opts) [])
            EngineHighsChoice -> EngineHighs (HighsConfig (oHighsCommand opts) (oSolverTimeLimit opts) [])
          sessionConfig = SessionConfig
            { scHorizon = horizon
            , scDegreeUnitFloor = floorAndScope
            , scQualifyingEarnedUnits = Figure qualifyingHalf Stated
            , scTermCapSource = capSource
            , scClearedChecks = clearanceMap
            , scCommitments = []
            , scDoubleCount = DoubleCountPolicy True S.empty []
            , scElectives = electives
            , scBareCoreqs = RejectUnverifiedBareCoreq
            , scApplicability = applicability
            , scGrantScope = RejectUnknownGrantSlots
            , scAssumeListedSlotUnits = oAssumeListedSlotUnits opts
            , scGradePolicy = GradePolicy False False False
            , scAllowedStatuses = S.singleton OpenSection
            , scTBAPolicy = RejectUnresolvedMeetings
            , scOfferingProjection = projection
            , scSolverConfig = solverConfig
            }
      result <- runSessionIterative engine (oTimeBudget opts) sessionConfig adapted
      case sessionProblem result of
        Right prob -> do
          let unused = unusedClearances (adCatalog adapted) prob clearanceKeys'
          if null unused
            then pure ()
            else die (unusedClearanceMessage (adCatalog adapted) unused)
        Left _ -> pure ()

      let header = runHeader opts programPath requirementsPath transcriptPath assumptionsPath
                     scopeText floorHalf qualifyingHalf capLine horizon
          meta = runMeta opts programPath requirementsPath transcriptPath assumptionsPath
                   scopeText floorHalf qualifyingHalf capLine horizon
      if oJson opts
        then BL.putStrLn (encode (sessionValue meta result))
        else TIO.putStrLn (header <> planSummary result)

requireJust :: String -> Maybe a -> IO a
requireJust flag = maybe (die (flag ++ " is required (see --help)")) pure

capacityLine :: Capacity -> Text
capacityLine capacity =
  "cap: " <> case capUnits capacity of
    Nothing -> "no Capacity estimate from the record"
    Just u -> T.pack (show u) <> " units per term from Capacity (not a college limit)"
  <> ": " <> T.pack (capNote capacity)

engineLabel :: Opts -> Text
engineLabel opts = case oEngine opts of
  EngineLpSolveChoice -> "lp_solve"
  EngineCbcChoice -> "cbc"
  EngineHighsChoice -> "highs"

engineCommand :: Opts -> FilePath
engineCommand opts = case oEngine opts of
  EngineLpSolveChoice -> oSolverCommand opts
  EngineCbcChoice -> oCbcCommand opts
  EngineHighsChoice -> oHighsCommand opts

solverLine :: Opts -> Text
solverLine opts =
  "  solver: " <> engineLabel opts <> " (" <> T.pack (engineCommand opts) <> "), per-call limit "
    <> maybe "none" (T.pack . show) (oSolverTimeLimit opts)
    <> ", global wall-clock budget " <> maybe "none" (T.pack . show) (oTimeBudget opts)
    <> "; horizon search: iterative prefixes, units only after the minimum completion is proved"

runHeader :: Opts -> FilePath -> FilePath -> FilePath -> Maybe FilePath -> Text -> HalfUnits -> HalfUnits
          -> Text -> [HorizonTerm] -> Text
runHeader opts programPath requirementsPath transcriptPath assumptionsPath scopeText floorHalf qualifyingHalf capLine horizon =
  T.unlines
    [ "plan-min"
    , "  program: " <> T.pack programPath
    , "  inputs: requirements=" <> T.pack requirementsPath
        <> ", transcript=" <> T.pack transcriptPath
        <> ", program=" <> T.pack programPath
        <> ", assumptions=" <> maybe "none" T.pack assumptionsPath
    , "  degree: floor " <> renderUnits floorHalf <> " units, scope " <> scopeText
        <> ", qualifying earned " <> renderUnits qualifyingHalf <> " units"
    , "  " <> capLine
    , "  horizon: " <> renderHorizon horizon <> "; projected terms are course-list projections with no timetable"
    , "  rules: open sections only; unresolved TBA meetings rejected; passing letter grades only "
        <> "(P/CR, in-progress, D not counted); GE+major double counting allowed"
    , "  scenario assumptions: --assume-transferable-counts " <> onOff (oAssumeTransferable opts)
        <> " (degree floor); --assume-listed-slot-units " <> onOff (oAssumeListedSlotUnits opts)
        <> " (unit-counted slots; full units assumed, caps and equivalency unverified)"
    , solverLine opts
    , "  credit: transcript and explicit assumptions only; not an official audit; no account, network, sign-in or registration"
    ]

renderHorizon :: [HorizonTerm] -> Text
renderHorizon = T.intercalate ", "
  . map (\h -> unTerm (htTerm h) <> (if htExact h then " (exact)" else " (projected)"))

runMeta :: Opts -> FilePath -> FilePath -> FilePath -> Maybe FilePath -> Text -> HalfUnits -> HalfUnits
        -> Text -> [HorizonTerm] -> Value
runMeta opts programPath requirementsPath transcriptPath assumptionsPath scopeText floorHalf qualifyingHalf capLine horizon =
  object
    [ "program" .= T.pack programPath
    , "inputs" .= object
        [ "requirements" .= T.pack requirementsPath
        , "transcript" .= T.pack transcriptPath
        , "program" .= T.pack programPath
        , "assumptions" .= maybe Null (String . T.pack) assumptionsPath
        ]
    , "degree" .= object
        [ "floor_half_units" .= halfUnitsNumber floorHalf
        , "scope" .= scopeText
        , "qualifying_earned_half_units" .= halfUnitsNumber qualifyingHalf
        ]
    , "cap" .= object
        [ "explicit" .= maybe False (const True) (oUnitCap opts)
        , "text" .= capLine
        ]
    , "horizon" .= [ object ["term" .= unTerm (htTerm h), "exact" .= htExact h] | h <- horizon ]
    , "rules" .= ("open sections only; unresolved TBA meetings rejected; passing letter grades only (P/CR, in-progress, D not counted); GE+major double counting allowed" :: Text)
    , "solver" .= object
        [ "engine" .= engineLabel opts
        , "command" .= T.pack (engineCommand opts)
        , "solver_time_limit_seconds" .= maybe Null (Number . realToFrac) (oSolverTimeLimit opts)
        , "time_budget_seconds" .= maybe Null (Number . realToFrac) (oTimeBudget opts)
        , "horizon_search" .= ("iterative-prefix" :: Text)
        ]
    , "scenario_assumptions" .= object
        [ "assume_transferable_counts" .= oAssumeTransferable opts
        , "assume_listed_slot_units" .= oAssumeListedSlotUnits opts
        ]
    , "credit_note" .= ("transcript and explicit assumptions only; not an official audit; no account, network, sign-in or registration" :: Text)
    ]

unusedClearanceMessage :: CatalogFacts -> [ClearanceKey] -> String
unusedClearanceMessage facts keys =
  "--clear key(s) not used by this plan: "
    <> T.unpack (T.intercalate "; "
        [ "'" <> unKey k <> "' (course: "
            <> (if null owners then "(none)" else T.intercalate "," (map unCourse owners))
            <> ")"
        | k <- keys, let owners = clearanceOwners facts k
        ])
    <> ". Remove them or check the exact keys with --list-clearances."

applyGrantAliases :: [(SlotId, SlotId)] -> Adapted -> Adapted
applyGrantAliases aliases adapted =
  adapted { adAssumptions = (adAssumptions adapted) { aaGrants = map remap (aaGrants (adAssumptions adapted)) } }
  where
    remap grant = case lookup (sgSlot grant) aliases of
      Nothing -> grant
      Just target -> grant
        { sgSlot = target
        , sgProvenance = FromScenario "grant-slot-alias"
            (unSlot (sgSlot grant) <> " -> " <> unSlot target <> ": " <> renderProvenance (sgProvenance grant))
        }

pathOr :: String -> Maybe FilePath -> Maybe FilePath -> IO FilePath
pathOr flag explicit fromFixture = case explicit of
  Just p -> pure p
  Nothing -> case fromFixture of
    Just p -> pure p
    Nothing -> die (flag ++ " FILE or --fixture DIR is required")

resolveSchedule :: FilePath -> (TermId, Season, SnapshotUse, Maybe FilePath) -> IO (TermId, Season, SnapshotUse, FilePath)
resolveSchedule dataDir (t, se, use, explicitPath) = do
  p <- case explicitPath of
    Just path -> pure path
    Nothing -> pure (dataDir ++ "/schedule-" ++ T.unpack (unTerm t) ++ ".json")
  pure (t, se, use, p)

halfUnits :: String -> Double -> IO HalfUnits
halfUnits what u =
  let n = round (u * 2) :: Int
  in if u >= 0 && abs (u * 2 - fromIntegral n) < 1e-9
       then pure (HalfUnits n)
       else die (what ++ " must be a non-negative whole number of half-units")

-- JSON ------------------------------------------------------------------------------------------------

sessionValue :: Value -> SessionResult -> Value
sessionValue meta result = object $
  [ "meta" .= meta ] ++
  [ "diagnostics" .= [diagnosticName d | d <- sessionDiagnostics result]
  , "setup_errors" .= sessionSetupErrors result
  , "problem" .= problemValue (sessionProblem result)
  , "solve" .= maybe Null solveValue (sessionSolve result)
  , "checks" .= map checkValue (sessionChecks result)
  , "assumptions" .= map renderProvenance (sessionAssumptions result)
  , "claim" .= claimValue result
  , "slot_unit_assumptions" .= slotUnitValue result
  ]

onOff :: Bool -> Text
onOff b = if b then "on" else "off"

claimValue :: SessionResult -> Value
claimValue result = case (sessionClaim result, sessionSolve result) of
  (Just claim, Just solved) -> object
    [ "kind" .= (case claim of
        ExactUnderAssumptions -> "optimal-under-stated-assumptions" :: Text
        VerifiedRelaxation _ -> "verified-relaxation"
        UnverifiedRelaxation _ -> "unverified-relaxation"
        UnderProjectedOfferings _ -> "under-projected-offerings")
    , "reference" .= (case claim of
        VerifiedRelaxation ref -> String ref
        _ -> Null)
    , "unverified_reasons" .= (case claim of
        UnverifiedRelaxation whys -> whys
        _ -> [])
    , "text" .= claimText claim (srOutcome solved)
    ]
  _ -> Null

-- | Every listed-slot figure the model relied on, and exactly which ones each returned plan assigns.
slotUnitValue :: SessionResult -> Value
slotUnitValue result = object
  [ "in_model" .= map one ambient
  , "in_model_note" .= ("each figure shapes the feasible set the claim covers, whether or not a returned plan assigns it" :: Text)
  , "exercised_by_plan" .=
      [ object ["plan" .= checkLabel check, "assumptions" .= map key (exercisedSlotUnits ambient (checkPlan check))]
      | check <- sessionChecks result ]
  , "returned_plans_only" .= enumerationWarning
  ]
  where
    ambient = sessionSlotUnitAssumptions result
    key a = object ["slot" .= unSlot (suaSlot a), "course" .= unCourse (suaCourse a)]
    one a = object
      [ "slot" .= unSlot (suaSlot a)
      , "course" .= unCourse (suaCourse a)
      , "half_units" .= halfUnitsNumber (suaUnits a)
      , "basis" .= (case suaBasis a of
          FixedCatalogUnits -> "fixed-catalog-units" :: Text
          TranscriptEarnedUnits -> "transcript-earned-units")
      , "text" .= renderProvenance (suaProvenance a)
      ]

problemValue :: Show e => Either e Problem -> Value
problemValue result = case result of
  Left err -> object ["status" .= ("compile-error" :: Text), "error" .= show err]
  Right prob -> object
    [ "status" .= ("compiled" :: Text)
    , "terms" .= map unTerm (probTerms prob)
    , "plannable" .= S.size (probPlannable prob)
    , "slots" .= length (probSlots prob)
    , "model" .= renderModelKind (probModelKind prob)
    , "model_size" .= modelSizeValue prob
    ]

modelSizeValue :: Problem -> Value
modelSizeValue prob =
  let (variables, constraints) = modelSize (buildModel prob)
  in object ["variables" .= variables, "constraints" .= constraints]

solveValue :: SolveResult -> Value
solveValue solved = case srOutcome solved of
  ProvenOptimal sol ties -> solvedValue (srModelKind solved) "proven-optimal" sol
    [ ("plans_returned", Number (fromIntegral (1 + length ties)))
    , ("other_plans_returned", Number (fromIntegral (length ties)))
    , ("enumeration_complete", Null)
    , ("enumeration_warning", String enumerationWarning)
    ]
  FeasibleNotProvenOptimal sol bounds -> solvedValue (srModelKind solved) "feasible-not-proven-optimal" sol
    [("stop_reason", String (obStopReason bounds))]
  ProvenInfeasible reasons -> object ["outcome" .= ("proven-infeasible" :: Text), "model" .= renderModelKind (srModelKind solved), "reason" .= reasons]
  Unknown why -> object ["outcome" .= ("unknown" :: Text), "model" .= renderModelKind (srModelKind solved), "reason" .= why]
  SolverFailure why -> object ["outcome" .= ("solver-failure" :: Text), "model" .= renderModelKind (srModelKind solved), "reason" .= why]

solvedValue :: ModelKind -> Text -> PlanSolution -> [(Text, Value)] -> Value
solvedValue kind tag sol extras = object $
  [ "outcome" .= tag
  , "model" .= renderModelKind kind
  , "completion_quarter" .= solCompletionQuarter sol
  , "attempted_half_units" .= halfUnitsNumber (solAttemptedUnits sol)
  , "earned_half_units" .= halfUnitsNumber (solEarnedUnits sol)
  , "degree_floor_half_units" .= maybe Null (Number . fromIntegral . halfUnitsNumber) (solDegreeFloorUnits sol)
  , "terms" .= map termValue (solTerms sol)
  , "slot_assignments" .= slotsValue sol
  ] ++ [K.fromText key .= value | (key, value) <- extras]

termValue :: PlannedTerm -> Value
termValue pt = object
  [ "term" .= unTerm (ptTerm pt)
  , "courses" .= map courseValue (ptCourses pt)
  , "elective_slack_half_units" .= halfUnitsNumber (ptElectiveSlack pt)
  ]

courseValue :: PlannedCourse -> Value
courseValue pc = object
  [ "course" .= unCourse (pcCourse pc)
  , "crn" .= maybe Null (String . unCrn) (pcCrn pc)
  , "attempted_half_units" .= halfUnitsNumber (pcAttempted pc)
  , "earned_half_units" .= halfUnitsNumber (pcEarned pc)
  , "degree_floor_half_units" .= maybe Null (Number . fromIntegral . halfUnitsNumber) (pcFloorUnits pc)
  ]

slotsValue :: PlanSolution -> Value
slotsValue sol = object
  [ K.fromText (unSlot sid) .= map unCourse courses | (sid, courses) <- M.toList (solSlotAssignments sol) ]

checkValue :: PlanCheck -> Value
checkValue check = object
  [ "plan" .= checkLabel check
  , "valid" .= isRight (checkVerdict check)
  , "errors" .= either (map show . NE.toList) (const []) (checkVerdict check)
  ]

halfUnitsNumber :: HalfUnits -> Int
halfUnitsNumber (HalfUnits n) = n

unCourse :: CourseId -> Text
unCourse (CourseId t) = t

unTerm :: TermId -> Text
unTerm (TermId t) = t

unSlot :: SlotId -> Text
unSlot (SlotId t) = t

unCrn :: Crn -> Text
unCrn (Crn t) = t

unKey :: ClearanceKey -> Text
unKey (ClearanceKey t) = t
