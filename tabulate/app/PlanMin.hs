{-# LANGUAGE OverloadedStrings #-}
-- | @plan-min@: run the minimum-quarter planner on a fixture directory or on individual files, using the
-- real schedule snapshots and the adapter.
module Main (main) where

import Control.Monad (forM)
import Data.Aeson (Value (..), encode, object, (.=))
import qualified Data.Aeson.Key as K
import qualified Data.ByteString.Lazy.Char8 as BL
import Data.Char (toLower)
import Data.Either (isRight)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (catMaybes)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (doesFileExist)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)
import Text.Read (readMaybe)

import Capacity (defaultRules, estimateCapacity, loads)
import Plan.Adapt
import Plan.Facts
import Plan.IR
import Plan.Scenario
import Plan.Session
import Plan.Solve (LpSolveConfig (..), buildModel, modelSize)
import qualified Programs as P
import Requirements (Slot (..), loadAssumptions, loadSlots)
import qualified Schedule as Sch
import qualified Transcript as Tr

-- Options ---------------------------------------------------------------------------------------------

data Opts = Opts
  { oFixture :: Maybe FilePath
  , oDataDir :: FilePath
  , oRequirements :: Maybe FilePath
  , oProgramFile :: Maybe FilePath
  , oTranscript :: Maybe FilePath
  , oAssumptions :: Maybe FilePath
  , oProgram :: Maybe String
  , oTerms :: [HorizonTerm]
  , oSchedules :: [(TermId, Season, SnapshotUse, Maybe FilePath)]
  , oDegreeFloor :: Maybe Double
  , oDegreeScopeText :: Text
  , oQualifyingEarned :: Double
  , oUnitCap :: Maybe Double
  , oAssumeTransferable :: Bool
  , oSolverTimeLimit :: Maybe Double
  , oSolverCommand :: FilePath
  , oSlack :: Bool
  , oJson :: Bool
  }

defaultOpts :: Opts
defaultOpts = Opts
  { oFixture = Nothing
  , oDataDir = "../data"
  , oRequirements = Nothing
  , oProgramFile = Nothing
  , oTranscript = Nothing
  , oAssumptions = Nothing
  , oProgram = Nothing
  , oTerms = []
  , oSchedules = []
  , oDegreeFloor = Nothing
  , oDegreeScopeText = "AS Transfer Degree - FH"
  , oQualifyingEarned = 0
  , oUnitCap = Nothing
  , oAssumeTransferable = False
  , oSolverTimeLimit = Nothing
  , oSolverCommand = "/usr/bin/lp_solve"
  , oSlack = False
  , oJson = False
  }

usage :: String
usage = unlines
  [ "usage: plan-min --fixture DIR --program SLUG [options]"
  , "       plan-min --requirements FILE --transcript FILE --program-file FILE [options]"
  , ""
  , "  --fixture DIR              read DIR/requirements.json, DIR/foothill.pesc.xml and DIR/ucsc-assumptions.toml"
  , "  --requirements FILE        requirement slots (JSON)"
  , "  --transcript FILE          Foothill PESC transcript"
  , "  --assumptions FILE         ucsc-assumptions.toml (optional)"
  , "  --program SLUG             program file under DATA_DIR/programs/SLUG.json"
  , "  --program-file FILE        the program slots file itself"
  , "  --data-dir DIR             where schedule-<term>.json and programs/ live (default ../data)"
  , "  --term TERM:SEASON[:exact|projected]   add a horizon term, e.g. 2027W:Winter (repeatable)"
  , "  --schedule TERM:SEASON[:FILE]   exact snapshot (default DATA_DIR/schedule-TERM.json)"
  , "  --history TERM:SEASON[:FILE]    historical snapshot for projection"
  , "  --degree-floor UNITS       the degree's unit floor (omitted: no floor)"
  , "  --degree-scope TEXT        whose units count toward the floor"
  , "  --qualifying-earned UNITS  earned units that already count toward the floor (default 0)"
  , "  --unit-cap UNITS           explicit per-term cap (default: Capacity estimate from the record)"
  , "  --assume-transferable-counts   Both/CSU catalog transferability counts earned units (stated assumption)"
  , "  --solver-time-limit SECONDS"
  , "  --solver-command PATH      lp_solve executable (default /usr/bin/lp_solve)"
  , "  --slack                    allow unnamed free-elective units (a stated relaxation)"
  , "  --json                     machine-readable output"
  ]

parseOpts :: [String] -> Either String Opts
parseOpts = go defaultOpts
  where
    go o [] = Right o { oTerms = reverse (oTerms o), oSchedules = reverse (oSchedules o) }
    go o ("--fixture" : v : rest) = go o { oFixture = Just v } rest
    go o ("--data-dir" : v : rest) = go o { oDataDir = v } rest
    go o ("--requirements" : v : rest) = go o { oRequirements = Just v } rest
    go o ("--program-file" : v : rest) = go o { oProgramFile = Just v } rest
    go o ("--transcript" : v : rest) = go o { oTranscript = Just v } rest
    go o ("--assumptions" : v : rest) = go o { oAssumptions = Just v } rest
    go o ("--program" : v : rest) = go o { oProgram = Just v } rest
    go o ("--term" : v : rest) = case parseTermSeason v of
      Just ts -> go o { oTerms = ts : oTerms o } rest
      Nothing -> Left ("--term needs TERM:SEASON, got " ++ v)
    go o ("--schedule" : v : rest) = case parseSchedule v of
      Just (t, se, p) -> go o { oSchedules = (t, se, UseExact, p) : oSchedules o } rest
      Nothing -> Left ("--schedule needs TERM:SEASON[:FILE], got " ++ v)
    go o ("--history" : v : rest) = case parseSchedule v of
      Just (t, se, p) -> go o { oSchedules = (t, se, UseHistorical, p) : oSchedules o } rest
      Nothing -> Left ("--history needs TERM:SEASON[:FILE], got " ++ v)
    go o ("--degree-floor" : v : rest) = case readMaybe v of
      Just u -> go o { oDegreeFloor = Just u } rest
      Nothing -> Left ("--degree-floor needs a number, got " ++ v)
    go o ("--degree-scope" : v : rest) = go o { oDegreeScopeText = T.pack v } rest
    go o ("--qualifying-earned" : v : rest) = case readMaybe v of
      Just u -> go o { oQualifyingEarned = u } rest
      Nothing -> Left ("--qualifying-earned needs a number, got " ++ v)
    go o ("--unit-cap" : v : rest) = case readMaybe v of
      Just u -> go o { oUnitCap = Just u } rest
      Nothing -> Left ("--unit-cap needs a number, got " ++ v)
    go o ("--assume-transferable-counts" : rest) = go o { oAssumeTransferable = True } rest
    go o ("--solver-time-limit" : v : rest) = case readMaybe v of
      Just u -> go o { oSolverTimeLimit = Just u } rest
      Nothing -> Left ("--solver-time-limit needs a number, got " ++ v)
    go o ("--solver-command" : v : rest) = go o { oSolverCommand = v } rest
    go o ("--slack" : rest) = go o { oSlack = True } rest
    go o ("--json" : rest) = go o { oJson = True } rest
    go _ (a : _) = Left ("unknown or incomplete argument: " ++ a)

parseTermSeason :: String -> Maybe HorizonTerm
parseTermSeason raw = case splitOn ':' raw of
  [t, se] -> term t se True
  [t, se, kind] -> case map toLower kind of
    "exact" -> term t se True
    "projected" -> term t se False
    _ -> Nothing
  _ -> Nothing
  where
    term t se exact = HorizonTerm (TermId (T.pack t)) <$> parseSeason se <*> pure exact

parseSchedule :: String -> Maybe (TermId, Season, Maybe FilePath)
parseSchedule raw = case splitOn ':' raw of
  [t, se] -> (,,) (TermId (T.pack t)) <$> parseSeason se <*> pure Nothing
  [t, se, p] -> (,,) (TermId (T.pack t)) <$> parseSeason se <*> pure (Just p)
  _ -> Nothing

parseSeason :: String -> Maybe Season
parseSeason raw = case map toLower raw of
  "fall" -> Just Fall
  "winter" -> Just Winter
  "spring" -> Just Spring
  "summer" -> Just Summer
  _ -> Nothing

splitOn :: Char -> String -> [String]
splitOn c s = case break (== c) s of
  (a, []) -> [a]
  (a, _ : b) -> a : splitOn c b

-- Running ---------------------------------------------------------------------------------------------

die :: String -> IO a
die msg = hPutStrLn stderr msg >> exitFailure

main :: IO ()
main = do
  args <- getArgs
  case parseOpts args of
    Left err -> hPutStrLn stderr (err ++ "\n\n" ++ usage) >> exitFailure
    Right opts -> run opts

run :: Opts -> IO ()
run opts = do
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

  floorAndScope <- case oDegreeFloor opts of
    Nothing -> pure Nothing
    Just u -> do
      h <- halfUnits "--degree-floor" u
      pure (Just (h, ScopeDegreeFloor (oDegreeScopeText opts)))
  qualifying <- halfUnits "--qualifying-earned" (oQualifyingEarned opts)
  capSource <- case oUnitCap opts of
    Just u -> do
      h <- halfUnits "--unit-cap" u
      pure (ExplicitTermCap h (FromScenario "explicit-unit-cap"
        ("stated on the command line: " <> renderUnits h <> " units per term")))
    Nothing -> pure (FromCapacityHeuristic (estimateCapacity defaultRules (loads transcript)))

  let adaptCfg = defaultAdaptConfig { acDegreeScope = snd <$> floorAndScope }
      geSlots = filter ((/= "major") . slGroup) requirementSlots
      assumptionSources = maybe [] (\p -> [AssumptionSource p assumptions]) assumptionsPath
      adaptInput = AdaptInput scheduleInputs
        [SlotSource requirementsPath geSlots, SlotSource programPath programSlots]
        [TranscriptInput transcriptPath transcript]
        assumptionSources
      adapted = adaptAll adaptCfg adaptInput
      applicability =
        if oAssumeTransferable opts
          then transferableCountsPolicy (snd <$> floorAndScope) (adCatalog adapted)
          else FailOnUnknown
      electives =
        if oSlack opts
          then RelaxedElectiveSlack (RefConcretePool S.empty (FromScenario "unnamed-elective-slack"
            "the request allows unnamed free-elective units in place of courses; this is a lower bound on a concrete elective universe"))
          else NoExtraElectives
      histories = [(t, se) | (t, se, UseHistorical, _) <- schedules]
      projection = case histories of
        [] -> ExactSchedulesOnly
        _ -> ProjectBySeason (M.fromList [(se, t) | (t, se) <- histories])
      solverConfig = LpSolveConfig (oSolverCommand opts) (oSolverTimeLimit opts)
      sessionConfig = SessionConfig
        { scHorizon = horizon
        , scDegreeUnitFloor = floorAndScope
        , scQualifyingEarnedUnits = qualifying
        , scTermCapSource = capSource
        , scDoubleCount = DoubleCountPolicy True S.empty []
        , scElectives = electives
        , scBareCoreqs = RejectUnverifiedBareCoreq
        , scApplicability = applicability
        , scGradePolicy = GradePolicy False False False
        , scAllowedStatuses = S.singleton OpenSection
        , scTBAPolicy = RejectUnresolvedMeetings
        , scOfferingProjection = projection
        , scSolverConfig = solverConfig
        }
  result <- runSession sessionConfig adapted
  if oJson opts
    then BL.putStrLn (encode (sessionValue result))
    else TIO.putStrLn (planSummary result)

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

sessionValue :: SessionResult -> Value
sessionValue result = object
  [ "diagnostics" .= [diagnosticName d | d <- sessionDiagnostics result]
  , "setup_errors" .= sessionSetupErrors result
  , "problem" .= problemValue (sessionProblem result)
  , "solve" .= maybe Null solveValue (sessionSolve result)
  , "checks" .= map checkValue (sessionChecks result)
  , "assumptions" .= map renderProvenance (sessionAssumptions result)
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
  ProvenOptimal sol ties -> solvedValue (srModelKind solved) "proven-optimal" sol [("ties" :: Text, length ties)]
  FeasibleNotProvenOptimal sol _ -> solvedValue (srModelKind solved) "feasible-not-proven-optimal" sol []
  ProvenInfeasible reasons -> object ["outcome" .= ("proven-infeasible" :: Text), "model" .= renderModelKind (srModelKind solved), "reason" .= reasons]
  Unknown why -> object ["outcome" .= ("unknown" :: Text), "model" .= renderModelKind (srModelKind solved), "reason" .= why]
  SolverFailure why -> object ["outcome" .= ("solver-failure" :: Text), "model" .= renderModelKind (srModelKind solved), "reason" .= why]

solvedValue :: ModelKind -> Text -> PlanSolution -> [(Text, Int)] -> Value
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
