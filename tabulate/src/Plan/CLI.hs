{-# LANGUAGE OverloadedStrings #-}
-- | Consumer-facing surface of @plan-min@: option parsing, required-fact validation, program listing,
-- clearance-key discovery and clearance checks. Kept in the library so the command-line contract can be
-- tested without spawning the executable.
module Plan.CLI
  ( EngineChoice (..)
  , Opts (..)
  , defaultOpts
  , parseOpts
  , validateOpts
  , usage
    -- * Clearances
  , clearancesFromOpts
  , clearanceKeys
  , clearanceOwners
  , validateClearanceKeys
  , unusedClearances
  , renderClearanceList
    -- * Programs
  , listProgramsText
  ) where

import Data.Char (toLower)
import Data.List (intercalate, sortOn)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import System.Directory (doesDirectoryExist)
import Text.Read (readMaybe)

import Plan.Adapt (SnapshotUse (..))
import Plan.Facts
import Plan.IR
import Plan.Session (HorizonTerm (..))
import qualified Programs as P

-- | The selectable solver backend. lp_solve remains the default for compatibility; cbc and highs are
-- explicit.
data EngineChoice = EngineLpSolveChoice | EngineCbcChoice | EngineHighsChoice
  deriving (Eq, Show)

-- | Everything the terminal command has parsed, before any file is read.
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
  , oGrantAliases :: [(SlotId, SlotId)]
  , oClearances :: [(ClearanceKey, Provenance)]
  , oDegreeFloor :: Maybe Double
  , oDegreeScopeText :: Maybe Text
  , oQualifyingEarned :: Maybe Double
  , oUnitCap :: Maybe Double
  , oAssumeListedSlotUnits :: Bool
  , oAssumeTransferable :: Bool
  , oSolverTimeLimit :: Maybe Double
  , oSolverCommand :: FilePath
  , oEngine :: EngineChoice
  , oCbcCommand :: FilePath
  , oHighsCommand :: FilePath
  , oTimeBudget :: Maybe Double
  , oSlack :: Bool
  , oJson :: Bool
  , oListPrograms :: Bool
  , oListClearances :: Bool
  , oHelp :: Bool
  } deriving (Eq, Show)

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
  , oGrantAliases = []
  , oClearances = []
  , oDegreeFloor = Nothing
  , oDegreeScopeText = Nothing
  , oQualifyingEarned = Nothing
  , oUnitCap = Nothing
  , oAssumeTransferable = False
  , oAssumeListedSlotUnits = False
  , oSolverTimeLimit = Nothing
  , oSolverCommand = "/usr/bin/lp_solve"
  , oEngine = EngineLpSolveChoice
  , oCbcCommand = "cbc"
  , oHighsCommand = "highs"
  , oTimeBudget = Nothing
  , oSlack = False
  , oJson = False
  , oListPrograms = False
  , oListClearances = False
  , oHelp = False
  }

usage :: String
usage = unlines
  [ "plan-min: minimum-quarter degree plan from local files"
  , ""
  , "usage:"
  , "  plan-min --fixture DIR --program SLUG [planning options]"
  , "  plan-min --requirements FILE --transcript FILE --program-file FILE [planning options]"
  , "  plan-min --list-programs [--data-dir DIR]"
  , "  plan-min --list-clearances --fixture DIR --program SLUG [input options]"
  , "  plan-min --help"
  , ""
  , "All inputs are local files. No account, sign-in, registration or network is used."
  , ""
  , "input options:"
  , "  --fixture DIR              read DIR/requirements.json, DIR/foothill.pesc.xml and DIR/ucsc-assumptions.toml"
  , "  --requirements FILE        requirement slots (JSON)"
  , "  --transcript FILE          Foothill PESC transcript"
  , "  --assumptions FILE         ucsc-assumptions.toml (optional; explicitly unverified transfer credit)"
  , "  --program SLUG             program file under DATA_DIR/programs/SLUG.json"
  , "  --program-file FILE        the program slots file itself"
  , "  --data-dir DIR             where schedule-<term>.json and programs/ live (default ../data)"
  , "  --term TERM:SEASON[:exact|projected]   horizon term, e.g. 2027W:Winter (repeatable)"
  , "  --schedule TERM:SEASON[:FILE]   exact snapshot (default DATA_DIR/schedule-TERM.json)"
  , "  --history TERM:SEASON[:FILE]    historical snapshot, used only for projected terms"
  , "  --grant-slot-alias FROM=TO      point an assumption grant at a loaded slot id (repeatable)"
  , ""
  , "graduation facts (required for a plan; never defaulted):"
  , "  --degree-floor UNITS       the degree's unit floor"
  , "  --degree-scope TEXT        whose units count toward it"
  , "  --qualifying-earned UNITS  earned units that already count toward it"
  , ""
  , "planning options:"
  , "  --unit-cap UNITS           explicit per-term cap; omitted = Capacity's estimate from the transcript,"
  , "                             labelled \"not a college limit\" (it is never hardcoded)"
  , "  --clear 'KEY=WHY'          state that an adapted RequiresClearance key is satisfied (repeatable;"
  , "                             run --list-clearances to see keys). No clearance is ever assumed."
  , "  --engine lp-solve|cbc|highs  solver backend (default lp-solve; cbc and highs are explicit)"
  , "  --solver-time-limit SECONDS  per-solver-call limit; the child is killed when it expires"
  , "  --time-budget SECONDS      strict global wall-clock budget for all horizon checks and tie"
  , "                             enumeration; the child is killed when the budget expires"
  , "  --assume-transferable-counts   Both/CSU catalog transferability counts earned units toward the"
  , "                             degree floor (stated assumption; slot units are not affected)"
  , "  --assume-listed-slot-units     a course a unit-counted slot lists counts its full units toward that"
  , "                             slot: fixed catalog units for a course still to take, transcript earned"
  , "                             units for a held one. A stated scenario assumption, off by default:"
  , "                             per-course caps, repeat/activity-family limits and equivalency are not"
  , "                             verified. Never applied to variable, unreadable, missing or conflicting"
  , "                             units, nor to a course held only through a stated equivalence (no"
  , "                             catalog fallback). A source's applicability always wins. Independent"
  , "                             of --assume-transferable-counts and of the degree floor. Output lists"
  , "                             every figure the model relied on and which ones each returned plan uses."
  , "                             Without it, an unknown slot figure fails the compile and the error says"
  , "                             whether this flag would supply it."
  , "  --solver-command PATH      lp_solve executable (default /usr/bin/lp_solve)"
  , "  --cbc-command PATH         cbc executable for --engine cbc (default cbc)"
  , "  --highs-command PATH       highs executable for --engine highs (default highs)"
  , "  --slack                    allow unnamed free-elective units (a stated relaxation)"
  , "  --json                     machine-readable output"
  , "  --list-clearances          list adapted RequiresClearance keys and exit"
  , "  --list-programs            list programs under DATA_DIR/programs and exit"
  , "  --help, -h                 this text"
  , ""
  , "conservative rules (not facts you supply):"
  , "  open sections only; unresolved TBA meetings rejected; passing letter grades only"
  , "  (P/CR, in-progress and D grades are not counted); GE and major double counting allowed."
  , ""
  , "examples:"
  , "  # PROGRAM_SLUG is one of the slugs printed by: plan-min --list-programs --data-dir ../data"
  , ""
  , "  # bundled fictional student; no private record is needed"
  , "  plan-min --fixture test/fixtures/students/terrence-ngo-nearly-done \\"
  , "    --program PROGRAM_SLUG --data-dir ../data \\"
  , "    --term 2027W:Winter:exact --term 2027S:Spring:exact \\"
  , "    --degree-floor 90 --degree-scope 'AS Transfer Degree - FH' --qualifying-earned 79 \\"
  , "    --assume-transferable-counts --solver-time-limit 30"
  , ""
  , "  # explicit files, including a clearance the user is stating"
  , "  plan-min --requirements ./requirements.json --transcript ./foothill.pesc.xml \\"
  , "    --program-file DATA_DIR/programs/PROGRAM_SLUG.json --data-dir ../data \\"
  , "    --term 2027W:Winter:exact --term 2027S:Spring:exact \\"
  , "    --degree-floor 90 --degree-scope 'YOUR DEGREE SCOPE' \\"
  , "    --qualifying-earned 41 --clear 'ENGL C1000 prerequisite 1=placement already satisfied'"
  , ""
  , "  plan-min --list-programs --data-dir ../data"
  , "  plan-min --list-clearances --fixture test/fixtures/students/terrence-ngo-nearly-done \\"
  , "    --program PROGRAM_SLUG --data-dir ../data \\"
  , "    --term 2027W:Winter:exact --term 2027S:Spring:exact"
  ]

parseOpts :: [String] -> Either String Opts
parseOpts = go defaultOpts
  where
    go o [] = Right o
      { oTerms = reverse (oTerms o)
      , oSchedules = reverse (oSchedules o)
      , oGrantAliases = reverse (oGrantAliases o)
      , oClearances = reverse (oClearances o)
      }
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
    go o ("--grant-slot-alias" : v : rest) = case break (== '=') v of
      (from, '=' : to) | not (null from) && not (null to) ->
        go o { oGrantAliases = (SlotId (T.pack from), SlotId (T.pack to)) : oGrantAliases o } rest
      _ -> Left ("--grant-slot-alias needs FROM=TO, got " ++ v)
    go o ("--clear" : v : rest) = case parseClearance v of
      Just c -> go o { oClearances = c : oClearances o } rest
      Nothing -> Left ("--clear needs 'KEY=WHY', got " ++ v)
    go o ("--degree-floor" : v : rest) = case readMaybe v of
      Just u -> go o { oDegreeFloor = Just u } rest
      Nothing -> Left ("--degree-floor needs a number, got " ++ v)
    go o ("--degree-scope" : v : rest) = go o { oDegreeScopeText = Just (T.pack v) } rest
    go o ("--qualifying-earned" : v : rest) = case readMaybe v of
      Just u -> go o { oQualifyingEarned = Just u } rest
      Nothing -> Left ("--qualifying-earned needs a number, got " ++ v)
    go o ("--unit-cap" : v : rest) = case readMaybe v of
      Just u -> go o { oUnitCap = Just u } rest
      Nothing -> Left ("--unit-cap needs a number, got " ++ v)
    go o ("--assume-transferable-counts" : rest) = go o { oAssumeTransferable = True } rest
    go o ("--assume-listed-slot-units" : rest) = go o { oAssumeListedSlotUnits = True } rest
    go o ("--solver-time-limit" : v : rest) = case readMaybe v of
      Just u -> go o { oSolverTimeLimit = Just u } rest
      Nothing -> Left ("--solver-time-limit needs a number, got " ++ v)
    go o ("--solver-command" : v : rest) = go o { oSolverCommand = v } rest
    go o ("--engine" : v : rest) = case map toLower v of
      "lp-solve" -> go o { oEngine = EngineLpSolveChoice } rest
      "lp_solve" -> go o { oEngine = EngineLpSolveChoice } rest
      "cbc" -> go o { oEngine = EngineCbcChoice } rest
      "highs" -> go o { oEngine = EngineHighsChoice } rest
      _ -> Left ("--engine must be lp-solve, cbc or highs, got " ++ v)
    go o ("--cbc-command" : v : rest) = go o { oCbcCommand = v } rest
    go o ("--highs-command" : v : rest) = go o { oHighsCommand = v } rest
    go o ("--time-budget" : v : rest) = case readMaybe v of
      Just u -> go o { oTimeBudget = Just u } rest
      Nothing -> Left ("--time-budget needs a number, got " ++ v)
    go o ("--slack" : rest) = go o { oSlack = True } rest
    go o ("--json" : rest) = go o { oJson = True } rest
    go o ("--list-programs" : rest) = go o { oListPrograms = True } rest
    go o ("--list-clearances" : rest) = go o { oListClearances = True } rest
    go o ("--help" : rest) = go o { oHelp = True } rest
    go o ("-h" : rest) = go o { oHelp = True } rest
    go _ (a : _) = Left ("unknown or incomplete argument: " ++ a)

parseClearance :: String -> Maybe (ClearanceKey, Provenance)
parseClearance raw = case break (== '=') raw of
  (key, '=' : why)
    | not (null key), not (null why) ->
        let keyText = T.pack key
        in Just (ClearanceKey keyText, FromScenario ("cli-clearance:" <> keyText) (T.pack why))
  _ -> Nothing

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

-- | Validate the command before any file is read. Planning modes require the graduation facts; listing
-- modes do not. Nothing about the degree is defaulted.
validateOpts :: Opts -> Either String ()
validateOpts o
  | oHelp o = Right ()
  | oListPrograms o = Right ()
  | oListClearances o = validateInputs o >> validateProgram o >> validateHorizon
  | otherwise = do
      validateInputs o
      validateProgram o
      validateFloor
      validateScope
      validateQualifying
      validateCap
      validateSolver
      validateBudget
      validateHorizon
  where
    validateFloor = case oDegreeFloor o of
      Nothing -> Left "--degree-floor UNITS is required (the graduation floor; there is no default)"
      Just u | u < 0 -> Left "--degree-floor must not be negative"
      _ -> Right ()
    validateScope = case oDegreeScopeText o of
      Nothing -> Left "--degree-scope TEXT is required (whose units count toward the floor)"
      Just t | T.null (T.strip t) -> Left "--degree-scope must not be empty"
      _ -> Right ()
    validateQualifying = case oQualifyingEarned o of
      Nothing -> Left "--qualifying-earned UNITS is required (use 0 if none; there is no default)"
      Just u | u < 0 -> Left "--qualifying-earned must not be negative"
      _ -> Right ()
    validateCap = case oUnitCap o of
      Just u | u < 0 -> Left "--unit-cap must not be negative"
      _ -> Right ()
    validateSolver = case oSolverTimeLimit o of
      Just u | u <= 0 -> Left "--solver-time-limit must be positive"
      _ -> Right ()
    validateBudget = case oTimeBudget o of
      Just u | u <= 0 -> Left "--time-budget must be positive"
      _ -> Right ()
    validateHorizon
      | null (oTerms o) && null [() | (_, _, UseExact, _) <- oSchedules o] =
          Left "--term TERM:SEASON is required (or give an exact --schedule; a horizon is never guessed)"
      | otherwise = Right ()

validateInputs :: Opts -> Either String ()
validateInputs o = do
  if oRequirements o /= Nothing || oFixture o /= Nothing
    then Right ()
    else Left "--requirements FILE or --fixture DIR is required"
  if oTranscript o /= Nothing || oFixture o /= Nothing
    then Right ()
    else Left "--transcript FILE or --fixture DIR is required"

validateProgram :: Opts -> Either String ()
validateProgram o
  | oProgram o /= Nothing || oProgramFile o /= Nothing = Right ()
  | otherwise = Left "--program SLUG or --program-file FILE is required"

-- | The user's stated clearances as a scenario map.
clearancesFromOpts :: Opts -> M.Map ClearanceKey Provenance
clearancesFromOpts = M.fromList . oClearances

-- | Every key the adapted facts actually use for a @RequiresClearance@ clause.
clearanceKeys :: CatalogFacts -> S.Set ClearanceKey
clearanceKeys facts = S.fromList
  [ k | clauses <- M.elems (cfPrereqs facts), RequiresClearance k _ _ <- clauses ]

-- | The courses whose @RequiresClearance@ clauses use this key.
clearanceOwners :: CatalogFacts -> ClearanceKey -> [CourseId]
clearanceOwners facts key =
  [ c
  | (c, clauses) <- M.toList (cfPrereqs facts)
  , RequiresClearance k _ _ <- clauses
  , k == key
  ]

-- | Reject typos before compiling: every supplied key must be an adapted @RequiresClearance@ key.
validateClearanceKeys :: CatalogFacts -> [ClearanceKey] -> Either String ()
validateClearanceKeys facts keys =
  let available = clearanceKeys facts
      bad = [k | k <- keys, not (k `S.member` available)]
  in if null bad
       then Right ()
       else Left ("unknown --clear key(s): " <> intercalate ", " (map (quote . unKey) bad)
                   ++ ". Keys must match an adapted RequiresClearance key; run --list-clearances to see them.")

-- | A supplied key is unused when none of its owner courses is plannable. A clearance only ever helps a
-- course that still has to be taken; a held course or a slot code that is already satisfied does not need
-- one. Such a key changes nothing and is rejected rather than silently recorded.
unusedClearances :: CatalogFacts -> Problem -> [ClearanceKey] -> [ClearanceKey]
unusedClearances facts prob keys =
  [ k | k <- keys, not (any (`S.member` probPlannable prob) (clearanceOwners facts k)) ]

-- | Human-readable list for @--list-clearances@.
renderClearanceList :: CatalogFacts -> Text
renderClearanceList facts
  | null rows = "no RequiresClearance keys in the adapted facts"
  | otherwise = T.unlines $
      [ "clearance keys in the adapted facts (use --clear 'KEY=WHY'):"
      , ""
      ] ++
      [ "  " <> unCourse c <> "  " <> unKey k <> "  " <> text
      | (c, k, text) <- sorted
      ]
  where
    rows = [ (c, k, text)
           | (c, clauses) <- M.toList (cfPrereqs facts)
           , RequiresClearance k text _ <- clauses
           ]
    sorted = sortOn (\(c, k, _) -> (unCourse c, unKey k)) rows

-- | Program slugs and titles under @DATA_DIR/programs@, plus the audit pseudo-program.
listProgramsText :: FilePath -> IO Text
listProgramsText dataDir = do
  programs <- P.listPrograms dataDir
  there <- doesDirectoryExist (P.programsDir dataDir)
  pure $ T.unlines $
    [ "programs under " <> T.pack (P.programsDir dataDir) <> ":" ]
      ++ [ "  " <> T.pack (P.prSlug p) <> "  " <> T.pack (P.prTitle p) <> auditNote p
         | p <- programs ]
      ++ [ "  (programs directory not found; only the audit pseudo-program is available)"
         | not there ]
  where
    auditNote p
      | P.prSlug p == P.auditSlug = "  (audit; no catalog file)"
      | otherwise = ""

quote :: Text -> String
quote t = "'" ++ T.unpack t ++ "'"

unKey :: ClearanceKey -> Text
unKey (ClearanceKey t) = t

unCourse :: CourseId -> Text
unCourse (CourseId t) = t
