{-# LANGUAGE OverloadedStrings #-}
-- | A real solver backend for the minimum-quarter planner (docs/degree-planner-design.md §6, §11).
--
-- 'buildModel' is a pure translation of a 'Problem' into the 'MIP' model: binaries @x(c,t)@, @y(s,t)@,
-- @z(c,r)@ and @u(t)@, integer slack @e(t)@, and the integer completion quarter @T@. 'solveProblemWith'
-- runs two exact passes through @lp_solve@ (via the @MIP@ package), reconstructs every plan from the
-- model solution and re-checks it with "Plan.Validate"; a plan the validator rejects becomes
-- 'SolverFailure', never a success.
module Plan.Solve
  ( LpSolveConfig (..)
  , defaultLpSolveConfig
  , lpSolveBackend
  , lpSolveBackendWith
  , CbcConfig (..), defaultCbcConfig
  , HighsConfig (..), defaultHighsConfig
  , SolverEngine (..)
  , Model (..)
  , buildModel, buildModelOn
  , modelSize
  , solveProblemWith
  , HorizonCheck (..), HorizonAnswer (..)
  , checkHorizon, checkHorizonFrom, searchHorizon, probeSlice, softLimit
  , solveIterativeWith, solveIterativeWithBudget
  , cbcBackend, cbcBackendWith, lpSolveIterativeBackend
  ) where

import Control.Exception (SomeException, evaluate, try)
import Data.List (sortOn)
import qualified Data.List.NonEmpty as NE
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust)
import Data.Scientific (Scientific, toRealFloat)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock (UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Numeric (showFFloat)
import Numeric.Optimization.MIP (Solution (..), Status (..), (.<=.), (.==.), (.>=.))
import qualified Numeric.Optimization.MIP as MIP
import Numeric.Optimization.MIP.Solver.Base (IsSolver (..), SolveOptions (..))
import Numeric.Optimization.MIP.Solver.CBC (CBC (..), cbc)
import Numeric.Optimization.MIP.Solver.LPSolve (LPSolve (..), lpSolve)

import Plan.Facts
import Plan.Highs (runHighs)
import Plan.IR
import Plan.Validate (validateSolution)

-- Configuration ---------------------------------------------------------------------------------------

-- | How to invoke @lp_solve@. The command is explicit, so an absolute path works without a PATH lookup;
-- the time limit is handed to @lp_solve@ as @-timeout@.
data LpSolveConfig = LpSolveConfig
  { lpSolverCommand :: FilePath
  , lpTimeLimitSeconds :: Maybe Double
  } deriving (Eq, Show)

defaultLpSolveConfig :: LpSolveConfig
defaultLpSolveConfig = LpSolveConfig "lp_solve" Nothing

lpSolveBackend :: SolverBackend
lpSolveBackend = lpSolveBackendWith defaultLpSolveConfig

lpSolveBackendWith :: LpSolveConfig -> SolverBackend
lpSolveBackendWith cfg = SolverBackend "lp_solve" (solveProblemWith cfg)

-- | How to invoke @cbc@. The default is MIP's own default command (@cbc@, no extra arguments), so this
-- measures the default backend rather than a tuned one.
data CbcConfig = CbcConfig
  { cbcSolverCommand :: FilePath
  , cbcTimeLimitSeconds :: Maybe Double
  , cbcSolverArgs :: [String]
  } deriving (Eq, Show)

defaultCbcConfig :: CbcConfig
defaultCbcConfig = CbcConfig "cbc" Nothing []

-- | How to invoke @highs@. Its @--time_limit@ counts wall-clock seconds.
data HighsConfig = HighsConfig
  { highsSolverCommand :: FilePath
  , highsTimeLimitSeconds :: Maybe Double
  , highsSolverArgs :: [String]
  } deriving (Eq, Show)

defaultHighsConfig :: HighsConfig
defaultHighsConfig = HighsConfig "highs" Nothing []

data SolverEngine
  = EngineLpSolve LpSolveConfig
  | EngineCbc CbcConfig
  | EngineHighs HighsConfig
  deriving (Eq, Show)

-- | The external command used to enforce a hard wall-clock limit. GNU coreutils' @timeout@ kills the
-- child; MIP's own solver time limits are advisory, and CBC can overshoot its @sec@ substantially.
hardTimeoutCommand :: FilePath
hardTimeoutCommand = "timeout"

engineTimeLimit :: SolverEngine -> Maybe Double
engineTimeLimit (EngineLpSolve cfg) = lpTimeLimitSeconds cfg
engineTimeLimit (EngineCbc cfg) = cbcTimeLimitSeconds cfg
engineTimeLimit (EngineHighs cfg) = highsTimeLimitSeconds cfg

setEngineTimeLimit :: Maybe Double -> SolverEngine -> SolverEngine
setEngineTimeLimit limit (EngineLpSolve cfg) = EngineLpSolve cfg {lpTimeLimitSeconds = limit}
setEngineTimeLimit limit (EngineCbc cfg) = EngineCbc cfg {cbcTimeLimitSeconds = limit}
setEngineTimeLimit limit (EngineHighs cfg) = EngineHighs cfg {highsTimeLimitSeconds = limit}

minLimit :: Maybe Double -> Maybe Double -> Maybe Double
minLimit Nothing y = y
minLimit x Nothing = x
minLimit (Just x) (Just y) = Just (min x y)

showSeconds :: Double -> String
showSeconds s = showFFloat (Just 3) (max 0.001 s) ""

remainingSeconds :: Maybe UTCTime -> IO (Maybe Double)
remainingSeconds Nothing = pure Nothing
remainingSeconds (Just deadline) = do
  now <- getCurrentTime
  pure (Just (max 0 (realToFrac (diffUTCTime deadline now))))

deadlineFrom :: Maybe Double -> IO (Maybe UTCTime)
deadlineFrom Nothing = pure Nothing
deadlineFrom (Just seconds) = do
  now <- getCurrentTime
  pure (Just (addUTCTime (realToFrac (max 0 seconds)) now))

-- Model -----------------------------------------------------------------------------------------------

-- | The MIP translation plus the maps needed to read a solution back.
data Model = Model
  { modelProblem :: MIP.Problem Scientific
  , modelX :: M.Map (CourseId, Int) MIP.Var
  , modelY :: M.Map (Crn, Int) MIP.Var
  , modelZ :: M.Map (SlotId, CourseId) MIP.Var
  , modelE :: M.Map Int MIP.Var
  , modelU :: M.Map Int MIP.Var
  , modelT :: MIP.Var
  , modelHorizon :: [TermId]
  }

-- | Variable and constraint counts, for diagnostics.
modelSize :: Model -> (Int, Int)
modelSize m = (S.size (MIP.variables (modelProblem m)), length (MIP.constraints (modelProblem m)))

unHalf :: HalfUnits -> Int
unHalf (HalfUnits n) = n

constE :: Int -> MIP.Expr Scientific
constE = MIP.constExpr . fromIntegral

sumVars :: [MIP.Var] -> MIP.Expr Scientific
sumVars = foldl' (\e v -> e + MIP.varExpr v) 0

-- | Pure translation of a 'Problem' into the MIP model of docs §6. Variables are named by indices so
-- that course codes containing spaces never reach the MPS file.
buildModel :: Problem -> Model
buildModel prob = buildModelOn (probTerms prob) prob

-- | Build the model for a prefix of the term list. Term positions stay 1-based inside the prefix; the
-- caller reconstructs against the full 'Problem', whose unused trailing terms become empty.
buildModelOn :: [TermId] -> Problem -> Model
buildModelOn terms prob = Model
  { modelProblem = mip
  , modelX = xVars
  , modelY = yVars
  , modelZ = zVars
  , modelE = eVars
  , modelU = uVars
  , modelT = tVar
  , modelHorizon = terms
  }
  where
    nTerms = length terms
    held = M.keysSet (probHeld prob)
    -- A course can appear in a valid plan only when the Problem carries the units the validator reads.
    usable = S.filter usableCourse (probPlannable prob)
    usableCourse c =
      M.member c (probAttemptedUnits prob)
        && M.member c (probEarnedUnits prob)
        && (not (isJust (probDegreeUnitFloor prob)) || M.member c (probDegreeFloorUnits prob))
    courseIx = M.fromList (zip (S.toList (usable `S.union` held)) [1 :: Int ..])
    ix c = fromMaybe 0 (M.lookup c courseIx)
    tVar = MIP.Var "T"

    offeredIn t c = case M.lookup t (probOfferings prob) of
      Just (CourseProjected offered) -> M.member c offered
      Just (SectionConstrained secs _) -> maybe False (not . null) (M.lookup c secs)
      Nothing -> False

    xVars = M.fromList
      [ ((c, i), MIP.Var (T.pack ("x" ++ show (ix c) ++ "_" ++ show i)))
      | (i, t) <- zip [1 ..] terms
      , c <- S.toList usable
      , offeredIn t c
      ]
    xByCourse = M.fromListWith (++) [(c, [v]) | ((c, _), v) <- M.toList xVars]
    xByTerm = M.fromListWith (++) [(i, [(c, v)]) | ((c, i), v) <- M.toList xVars]

    yEntries =
      [ ((secCrn s, i), (c, i), MIP.Var (T.pack ("y" ++ show i ++ "_" ++ show (ix c) ++ "_" ++ show j)))
      | (i, t) <- zip [1 ..] terms
      , Just (SectionConstrained secs _) <- [M.lookup t (probOfferings prob)]
      , c <- S.toList usable
      , M.member (c, i) xVars
      , (j, s) <- zip [0 :: Int ..] (sortOn secCrn (M.findWithDefault [] c secs))
      ]
    yVars = M.fromList [(k, v) | (k, _, v) <- yEntries]
    yByCourseTerm = M.fromListWith (++) [(ck, [v]) | (_, ck, v) <- yEntries]

    zEntries =
      [ ((sid, c), MIP.Var (T.pack ("z" ++ show ri ++ "_" ++ show (ix c))))
      | (ri, slot) <- zip [1 :: Int ..] (probSlots prob)
      , let sid = slotId slot
      , c <- S.toList (slotCodes slot)
      , c `S.member` usable || c `S.member` held
      ]
    zVars = M.fromList zEntries
    zBySlot = M.fromListWith (++) [(sid, [(c, v)]) | ((sid, c), v) <- zEntries]
    zByCourse = M.fromListWith (++) [(c, [(sid, v)]) | ((sid, c), v) <- zEntries]

    eVars = if probAllowSlack prob
      then M.fromList [(i, MIP.Var (T.pack ("e_" ++ show i))) | i <- [1 .. nTerms]]
      else M.empty
    uVars = if probAllowSlack prob
      then M.fromList [(i, MIP.Var (T.pack ("u_" ++ show i))) | i <- [1 .. nTerms]]
      else M.empty

    capOf t = unHalf (fromMaybe 0 (M.lookup t (probTermCaps prob)))
    slackExprAt i = maybe 0 MIP.varExpr (M.lookup i eVars)
    heldConst a = constE (if a `S.member` held then 1 else 0)
    priorExpr a i = heldConst a + sumVars [v | j <- [1 .. i - 1], Just v <- [M.lookup (a, j) xVars]]
    uptoExpr a i = heldConst a + sumVars [v | j <- [1 .. i], Just v <- [M.lookup (a, j) xVars]]

    takeOnce = [sumVars (M.findWithDefault [] c xByCourse) .<=. constE 1 | c <- S.toList usable]

    -- A course the student is registered in is taken in its own term; the problem already offers it
    -- nowhere else and in no other section. A horizon that stops short of that term, or cannot carry the
    -- course, has no plan: the completion quarter is pushed past its own upper bound.
    pinCons =
      [ case lookup t (zip terms [1 :: Int ..]) >>= \i -> M.lookup (c, i) xVars of
          Just x -> MIP.varExpr x .==. constE 1
          Nothing -> MIP.varExpr tVar .>=. constE (nTerms + 1)
      | (c, (t, _)) <- M.toList (pinnedCourses prob) ]

    attemptedOf c = unHalf (fromMaybe 0 (M.lookup c (probAttemptedUnits prob)))
    capExprAt i = foldl' (\e (c, v) -> e + fromIntegral (attemptedOf c) * MIP.varExpr v) 0
                         (M.findWithDefault [] i xByTerm)
    capCons =
      [ (capExprAt i + slackExprAt i) .<=. constE (capOf t)
      | (i, t) <- zip [1 ..] terms
      ]

    prereqCons =
      [ MIP.varExpr x .<=. foldl' (\e a -> e + priorExpr a i) 0 (NE.toList alts)
      | c <- S.toList usable
      , alts <- M.findWithDefault [] c (probPrereqs prob)
      , not (any (`S.member` held) (NE.toList alts))
      , (i, _) <- zip [1 ..] terms
      , Just x <- [M.lookup (c, i) xVars]
      ]

    coreqCons = concat
      [ case q of
          CqPriorOrConcurrent alts
            | any (`S.member` held) (NE.toList alts) -> []
            | otherwise ->
                [ MIP.varExpr x .<=. foldl' (\e a -> e + uptoExpr a i) 0 (NE.toList alts)
                | (i, _) <- zip [1 ..] terms
                , Just x <- [M.lookup (c, i) xVars] ]
          CqRequireSameTerm alts ->
            [ MIP.varExpr x .<=. sumVars
                [v | a <- NE.toList alts, Just v <- [M.lookup (a, i) xVars]]
            | (i, _) <- zip [1 ..] terms
            , Just x <- [M.lookup (c, i) xVars] ]
      | c <- S.toList usable
      , q <- M.findWithDefault [] c (probCoreqs prob)
      ]

    barCons =
      [ MIP.varExpr x .<=. (constE (1 - h) - sumVars [v | j <- [1 .. i], Just v <- [M.lookup (a, j) xVars]])
      | c <- S.toList usable
      , a <- S.toList (M.findWithDefault S.empty c (probEnrollmentBars prob))
      , a /= c
      , let h = if a `S.member` held then 1 else 0
      , (i, _) <- zip [1 ..] terms
      , Just x <- [M.lookup (c, i) xVars]
      ]

    sectionCons =
      [ sumVars (M.findWithDefault [] (c, i) yByCourseTerm) .==. MIP.varExpr x
      | (i, t) <- zip [1 ..] terms
      , Just (SectionConstrained secs _) <- [M.lookup t (probOfferings prob)]
      , c <- S.toList usable
      , M.member c secs
      , Just x <- [M.lookup (c, i) xVars]
      ]

    conflictCons =
      [ MIP.varExpr y1 + MIP.varExpr y2 .<=. constE 1
      | (i, t) <- zip [1 ..] terms
      , Just (SectionConstrained _ conflicts) <- [M.lookup t (probOfferings prob)]
      , (a, b) <- S.toList conflicts
      , Just y1 <- [M.lookup (a, i) yVars]
      , Just y2 <- [M.lookup (b, i) yVars]
      ]

    slotZ sid = M.findWithDefault [] sid zBySlot
    unitExpr sid = foldl' (\e (c, v) ->
        e + fromIntegral (unHalf (fromMaybe 0 (M.lookup (sid, c) (probSlotUnits prob)))) * MIP.varExpr v) 0 (slotZ sid)

    slotCons = concat
      [ [sumVars [v | (_, v) <- slotZ sid] .>=. constE k
        | Just k <- [slotMinCourses slot]]
        ++ [unitExpr sid .>=. constE (unHalf need)
           | Just need <- [slotMinUnits slot]]
        ++ [MIP.varExpr v .==. 0
           | (c, v) <- slotZ sid, subjectOf c `S.member` slotExcludedSubjects slot]
        ++ [MIP.varExpr v .==. 0
           | (c, v) <- slotZ sid, isJust (slotMinUnits slot)
           , not (M.member (sid, c) (probSlotUnits prob))]
        ++ [sumVars [v | (c, v) <- slotZ sid, subjectOf c == subj] .<=. constE 1
           | slotDistinctSubjects slot
           , subj <- S.toList (S.fromList [subjectOf c | (c, _) <- slotZ sid])]
        ++ [MIP.varExpr v .<=. constE (if c `S.member` held then 1 else 0) + sumVars (M.findWithDefault [] c xByCourse)
           | (c, v) <- slotZ sid]
      | slot <- probSlots prob
      , let sid = slotId slot
      ]

    mutexCons =
      [ sumVars zs .<=. constE 1
      | grp <- probMutexGroups prob
      , c <- S.toList (M.keysSet zByCourse)
      , let zs = [v | (sid, v) <- M.findWithDefault [] c zByCourse, sid `S.member` grp]
      , not (null zs)
      ]

    floorCons = case probDegreeUnitFloor prob of
      Nothing -> []
      Just (need, earned) ->
        [ constE (unHalf earned)
            + foldl' (\e ((c, _), x) -> e + fromIntegral (unHalf (fromMaybe 0 (M.lookup c (probDegreeFloorUnits prob))))
                                              * MIP.varExpr x) 0 (M.toList xVars)
            + sumVars (M.elems eVars)
          .>=. constE (unHalf need) ]

    completionCons =
      [ MIP.varExpr tVar .>=. fromIntegral i * MIP.varExpr x | ((_, i), x) <- M.toList xVars ]
        ++ [ MIP.varExpr tVar .>=. fromIntegral i * MIP.varExpr u | (i, u) <- M.toList uVars ]

    slackCons =
      [ MIP.varExpr e .<=. fromIntegral (max 0 (capOf t)) * MIP.varExpr u
      | (i, t) <- zip [1 ..] terms
      , Just e <- [M.lookup i eVars]
      , Just u <- [M.lookup i uVars] ]
        ++ [ MIP.varExpr e .>=. MIP.varExpr u
           | (i, _) <- zip [1 ..] terms
           , Just e <- [M.lookup i eVars]
           , Just u <- [M.lookup i uVars] ]

    binaryVars = M.elems xVars ++ M.elems yVars ++ M.elems zVars ++ M.elems uVars
    domains = M.fromList $
      [(v, (MIP.IntegerVariable, (MIP.Finite 0, MIP.Finite 1))) | v <- binaryVars]
        ++ [(e, (MIP.IntegerVariable, (MIP.Finite 0, MIP.Finite (fromIntegral (max 0 (capOf t))))))
           | (i, t) <- zip [1 ..] terms, Just e <- [M.lookup i eVars]]
        ++ [(tVar, (MIP.IntegerVariable, (MIP.Finite 0, MIP.Finite (fromIntegral nTerms))))]

    mip = MIP.def
      { MIP.name = Just "degree-plan"
      , MIP.objectiveFunction = MIP.def
          { MIP.objDir = MIP.OptMin
          , MIP.objExpr = MIP.varExpr tVar
          }
      , MIP.constraints = concat
          [ takeOnce, pinCons, capCons, prereqCons, coreqCons, barCons, sectionCons, conflictCons
          , slotCons, mutexCons, floorCons, completionCons, slackCons ]
      , MIP.varDomains = domains
      }

-- Solving ---------------------------------------------------------------------------------------------

runSolverEngineHard :: Maybe Double -> SolverEngine -> MIP.Problem Scientific -> IO (MIP.Solution Scientific)
runSolverEngineHard hard (EngineLpSolve cfg) p =
  let base = lpSolve {lpSolvePath = lpSolverCommand cfg}
      solver = case hard of
        Nothing -> base
        Just sec -> base
          { lpSolvePath = hardTimeoutCommand
          , lpSolveArgs = [showSeconds sec, lpSolverCommand cfg]
          }
  in solve solver (MIP.def {solveTimeLimit = lpTimeLimitSeconds cfg}) p
runSolverEngineHard hard (EngineCbc cfg) p =
  let base = cbc {cbcPath = cbcSolverCommand cfg, cbcArgs = cbcSolverArgs cfg ++ cbcWallClock}
      solver = case hard of
        Nothing -> base
        Just sec -> base
          { cbcPath = hardTimeoutCommand
          , cbcArgs = [showSeconds sec, cbcSolverCommand cfg] ++ cbcArgs base
          }
  in solve solver (MIP.def {solveTimeLimit = cbcTimeLimitSeconds cfg}) p
runSolverEngineHard hard (EngineHighs cfg) p =
  let (command, wrapper) = case hard of
        Nothing -> (highsSolverCommand cfg, [])
        Just sec -> (hardTimeoutCommand, [showSeconds sec, highsSolverCommand cfg])
  in runHighs command (wrapper ++ highsSolverArgs cfg) (highsTimeLimitSeconds cfg) p

-- | CBC counts CPU seconds against its @sec@ limit unless told otherwise, and the kill that backs the
-- limit counts wall-clock seconds. On a machine that gives the solver a fraction of a CPU the kill then
-- always comes first, and a killed solver reports nothing, the plan it held included. These arguments
-- make the limit wall-clock; @-import@ is needed because MIP puts the model file straight after them, and
-- CBC reads a bare file name only as its first argument.
cbcWallClock :: [String]
cbcWallClock = ["-timeMode", "elapsed", "-import"]

-- | Run one solver call under the remaining global wall-clock budget and under the engine's per-solve
-- limit, whichever is smaller. A finite limit is enforced by an external @timeout@ wrapper, so a solver
-- that ignores its own soft limit (CBC can) is killed rather than allowed to overrun. The solution fields
-- are forced inside the exception boundary because MIP's CBC parser can raise a lazy 'error' for a
-- timeout header.
runSolverSafeEngineAt :: Maybe UTCTime -> SolverEngine -> MIP.Problem Scientific -> IO (Either Text (MIP.Solution Scientific))
runSolverSafeEngineAt deadline engine p = do
  remaining <- remainingSeconds deadline
  let limit = minLimit (engineTimeLimit engine) remaining
  case limit of
    Just sec | sec <= 0 -> pure (Left "global wall-clock budget exhausted")
    _ -> do
      -- The solver is asked to stop before the kill, so that it can still write out the plan it has.
      let engine' = setEngineTimeLimit (softLimit <$> limit) engine
      r <- try (do
        s <- runSolverEngineHard limit engine' p
        _ <- evaluate (solStatus s)
        _ <- evaluate (maybe 0 id (solObjectiveValue s))
        _ <- evaluate (sum (M.elems (solVariables s)))
        pure s) :: IO (Either SomeException (MIP.Solution Scientific))
      pure $ case r of
        Left e -> Left (T.pack (show e))
        Right s -> Right s

-- | The limit handed to the solver itself for a call that is killed after @hard@ seconds. A solver killed
-- at its own limit returns nothing, an incumbent included; one that stops a little early can report it.
softLimit :: Double -> Double
softLimit hard = hard * 0.8

runSolverSafeEngine :: SolverEngine -> MIP.Problem Scientific -> IO (Either Text (MIP.Solution Scientific))
runSolverSafeEngine = runSolverSafeEngineAt Nothing

runSolverSafe :: LpSolveConfig -> MIP.Problem Scientific -> IO (Either Text (MIP.Solution Scientific))
runSolverSafe = runSolverSafeEngine . EngineLpSolve

sciToInt :: Scientific -> Int
sciToInt s = round (toRealFloat s :: Double)

valueOf :: MIP.Solution Scientific -> MIP.Var -> Int
valueOf sol v = case M.lookup v (solVariables sol) of
  Nothing -> 0
  Just s -> sciToInt s

hasIncumbent :: MIP.Solution Scientific -> Bool
hasIncumbent sol =
  isJust (solObjectiveValue sol)
    || any (/= 0) (map sciToInt (M.elems (solVariables sol)))

tFromSolution :: Model -> MIP.Solution Scientific -> Int
tFromSolution model sol = case M.lookup (modelT model) (solVariables sol) of
  Just s -> sciToInt s
  Nothing -> maybe 0 sciToInt (solObjectiveValue sol)

unitsObjective :: Problem -> Model -> MIP.Expr Scientific
unitsObjective prob model =
  foldl' (\e ((c, _), x) ->
      e + fromIntegral (unHalf (fromMaybe 0 (M.lookup c (probAttemptedUnits prob)))) * MIP.varExpr x)
    0 (M.toList (modelX model))
    + sumVars (M.elems (modelE model))

unitsOfSolution :: Problem -> Model -> MIP.Solution Scientific -> Int
unitsOfSolution prob model sol =
  sum [unHalf (fromMaybe 0 (M.lookup c (probAttemptedUnits prob)))
       | ((c, _), x) <- M.toList (modelX model), valueOf sol x > 0]
    + sum [max 0 (valueOf sol e) | e <- M.elems (modelE model)]

pass1Problem :: Model -> MIP.Problem Scientific
pass1Problem = modelProblem

-- | Pass 1 with the completion quarter bounded below, for a horizon whose prefixes shorter than @lower@
-- are already proven infeasible. The bound removes no plan, and it lets the solver stop at the first plan
-- that meets it rather than go on to prove that none finishes sooner.
pass1ProblemFrom :: Int -> Model -> MIP.Problem Scientific
pass1ProblemFrom lower model =
  let p = modelProblem model
      raise (kind, (_, upper)) = (kind, (MIP.Finite (fromIntegral lower), upper))
  in p {MIP.varDomains = M.adjust raise (modelT model) (MIP.varDomains p)}

pass2Problem :: Problem -> Model -> Int -> MIP.Problem Scientific
pass2Problem prob model tstar =
  (modelProblem model)
    { MIP.objectiveFunction = MIP.def
        { MIP.objDir = MIP.OptMin
        , MIP.objExpr = unitsObjective prob model
        }
    , MIP.constraints = MIP.constraints (modelProblem model) ++ [MIP.varExpr (modelT model) .==. constE tstar]
    }

addCuts :: [MIP.Constraint Scientific] -> MIP.Problem Scientific -> MIP.Problem Scientific
addCuts cuts p = p {MIP.constraints = MIP.constraints p ++ cuts}

noGoodCut :: Model -> MIP.Solution Scientific -> MIP.Constraint Scientific
noGoodCut model sol =
  foldl' (\e v -> if valueOf sol v > 0 then e + MIP.varExpr v else e - MIP.varExpr v) 0 allX
    .<=. constE (countOn - 1)
  where
    allX = M.elems (modelX model)
    countOn = length [v | v <- allX, valueOf sol v > 0]

-- | Read a model solution back as a 'PlanSolution'. The summary figures are looked up in the problem,
-- never trusted from the solver's objective.
reconstructSolution :: Problem -> Model -> MIP.Solution Scientific -> Either Text PlanSolution
reconstructSolution prob model sol = do
  plannedTerms <- traverse plannedTerm (zip [1 ..] (probTerms prob))
  let planned = concatMap ptCourses plannedTerms
      slackTotal = sum [ptElectiveSlack pt | pt <- plannedTerms]
      attempted = sum [pcAttempted pc | pc <- planned] + slackTotal
      earned = sum [pcEarned pc | pc <- planned] + slackTotal
      floorTotal = if isJust (probDegreeUnitFloor prob)
        then Just (sum [fromMaybe 0 (pcFloorUnits pc) | pc <- planned] + slackTotal)
        else Nothing
      completion = foldl' (\m (i, pt) ->
          if null (ptCourses pt) && ptElectiveSlack pt == 0 then m else max m i)
        0 (zip [1 ..] plannedTerms)
      assignments = M.fromList
        [ (slotId slot, [c | c <- S.toList (slotCodes slot)
                           , Just z <- [M.lookup (slotId slot, c) (modelZ model)]
                           , valueOf sol z == 1])
        | slot <- probSlots prob ]
  pure PlanSolution
    { solCompletionQuarter = completion
    , solAttemptedUnits = attempted
    , solEarnedUnits = earned
    , solDegreeFloorUnits = floorTotal
    , solTerms = plannedTerms
    , solSlotAssignments = assignments
    }
  where
    plannedTerm (i, t) = do
      pcs <- traverse (plannedCourse i t) courseList
      pure (PlannedTerm t pcs (slackAt i))
      where
        courseList = [c | c <- S.toList (probPlannable prob)
                        , Just x <- [M.lookup (c, i) (modelX model)]
                        , valueOf sol x == 1]

    plannedCourse i t c = do
      crn <- crnFor i t c
      pure PlannedCourse
        { pcCourse = c
        , pcCrn = crn
        , pcAttempted = M.findWithDefault 0 c (probAttemptedUnits prob)
        , pcEarned = M.findWithDefault 0 c (probEarnedUnits prob)
        , pcFloorUnits = if isJust (probDegreeUnitFloor prob)
            then M.lookup c (probDegreeFloorUnits prob)
            else Nothing
        }

    crnFor i t c = case M.lookup t (probOfferings prob) of
      Just (SectionConstrained secs _) ->
        case [secCrn s | s <- M.findWithDefault [] c secs
             , Just y <- [M.lookup (secCrn s, i) (modelY model)]
             , valueOf sol y == 1] of
          (crn : _) -> Right (Just crn)
          [] -> Left ("no section chosen for " <> T.pack (show c) <> " in " <> T.pack (show t))
      _ -> Right Nothing

    slackAt i = HalfUnits (if probAllowSlack prob
      then maybe 0 (valueOf sol) (M.lookup i (modelE model))
      else 0)

-- | A plan's course/term map and slot assignment, the key used to keep ties distinct.
type PlanKey = ([(CourseId, Int)], [(SlotId, [CourseId])])

planKey :: PlanSolution -> PlanKey
planKey sol =
  ( [ (pcCourse pc, i) | (i, pt) <- zip [1 ..] (solTerms sol), pc <- ptCourses pt ]
  , M.toList (solSlotAssignments sol) )

-- | Keep the first plan for each course/term map and slot assignment. The no-good cut already makes a
-- repeated course/term map impossible, but the key also keeps distinct section choices from inflating a
-- level the design counts as one course schedule.
dedupPlans :: [PlanSolution] -> [PlanSolution]
dedupPlans = go S.empty
  where
    go _ [] = []
    go seen (p : ps)
      | planKey p `S.member` seen = go seen ps
      | otherwise = p : go (S.insert (planKey p) seen) ps

checkPlan :: Problem -> PlanSolution -> Either Text ()
checkPlan prob sol = case validateSolution prob sol of
  Right () -> Right ()
  Left errs -> Left ("backend produced a plan the validator rejects: " <> T.pack (show (NE.toList errs)))

validateOutcome :: Problem -> SolveOutcome -> SolveOutcome
validateOutcome prob outcome = case outcome of
  ProvenOptimal s ties -> case [e | p <- s : ties, Left e <- [checkPlan prob p]] of
    (e : _) -> SolverFailure e
    [] -> outcome
  FeasibleNotProvenOptimal s bounds -> case checkPlan prob s of
    Right () -> FeasibleNotProvenOptimal s bounds
    Left e -> SolverFailure e
  _ -> outcome

-- | Enumerate the other optima after one has been proved. Each round adds a no-good cut over the
-- chosen @(course, term)@ set; a round that proves a worse objective, or infeasibility, ends it.
enumerateTies :: Maybe UTCTime -> SolverEngine -> Problem -> Model -> Int -> Int
              -> MIP.Solution Scientific -> IO (Either Text [MIP.Solution Scientific])
enumerateTies deadline engine prob model tstar ustar first = go (0 :: Int) [noGoodCut model first] []
  where
    go count cuts acc
      | count >= 100 = pure (Right (reverse acc))
      | otherwise = do
          r <- runSolverSafeEngineAt deadline engine (addCuts cuts (pass2Problem prob model tstar))
          case r of
            Left _ -> pure (Right (reverse acc))
            Right s -> case solStatus s of
              StatusInfeasible -> pure (Right (reverse acc))
              StatusOptimal
                | unitsOfSolution prob model s /= ustar -> pure (Right (reverse acc))
                | otherwise -> go (count + 1) (noGoodCut model s : cuts) (s : acc)
              _ -> pure (Right (reverse acc))


-- Horizon search --------------------------------------------------------------------------------------

-- | What one solve said of its model. A plan it carries is one the validator accepts.
data HorizonCheck
  = HorizonInfeasible
  | HorizonOptimal PlanSolution               -- ^ the solver proved that no plan in the model finishes sooner
  | HorizonUnknown (Maybe PlanSolution) Text  -- ^ the solver stopped without a proof; it may still hold a plan
  | HorizonCheckFailure Text
  deriving (Eq, Show)

data HorizonAnswer
  = HorizonsProven PlanSolution
  | HorizonsCandidate PlanSolution Int Text
  | HorizonsInfeasible
  | HorizonsUnknown Text
  | HorizonFailure Text
  deriving (Eq, Show)

-- | Find the soonest completion over the horizons @0..n@ with one solve of the whole horizon.
--
-- The solve is told what is already known. @probe k@ asks whether any plan fits the first @k@ terms and
-- is meant to be cheap: prefixes are probed shortest first, and the first one a probe cannot settle ends
-- the probing. Every shorter prefix is by then proven infeasible, so @whole k@ solves the whole horizon
-- with the completion quarter bounded below by @k@. That one model yields the plan and, when the solver
-- finishes, its proof; a plan that meets the bound is proven the moment it is found.
searchHorizon :: (Int -> IO HorizonCheck) -> (Int -> IO HorizonCheck) -> Int -> IO HorizonAnswer
searchHorizon probe whole n = ascend 0
  where
    ascend k
      | k >= n = settle k <$> whole k
      | otherwise = do
          hc <- probe k
          case hc of
            HorizonInfeasible -> ascend (k + 1)
            HorizonUnknown Nothing _ -> settle k <$> whole k
            _ -> pure (settle k hc)

    -- What a solve says once every horizon below @lower@ is proven infeasible.
    settle lower hc = case hc of
      HorizonCheckFailure err -> HorizonFailure err
      HorizonInfeasible -> HorizonsInfeasible
      HorizonOptimal plan -> held lower plan Nothing
      HorizonUnknown (Just plan) reason -> held lower plan (Just reason)
      HorizonUnknown Nothing reason -> HorizonsUnknown reason

    held lower plan stopped
      | c < lower = HorizonFailure "a feasible plan contradicts a proven infeasible horizon"
      | c == lower = HorizonsProven plan
      | otherwise = maybe (HorizonsProven plan) (HorizonsCandidate plan lower) stopped
      where c = solCompletionQuarter plan

-- | Ask whether any plan finishes within the first @k@ terms.
checkHorizon :: Maybe UTCTime -> SolverEngine -> Problem -> Int -> IO HorizonCheck
checkHorizon = checkHorizonFrom 0

-- | Solve the first @k@ terms with the completion quarter bounded below by @lower@, which the caller has
-- proven. The model is built for the prefix only; reconstruction still uses the full 'Problem', so the
-- returned plan has the full term list.
checkHorizonFrom :: Int -> Maybe UTCTime -> SolverEngine -> Problem -> Int -> IO HorizonCheck
checkHorizonFrom lower deadline engine prob k = do
  let model = buildModelOn (take k (probTerms prob)) prob
      planOf sol = do
        plan <- reconstructSolution prob model sol
        if solCompletionQuarter plan > k
          then Left "a plan claims a completion beyond its horizon"
          else plan <$ checkPlan prob plan
  r <- runSolverSafeEngineAt deadline engine (pass1ProblemFrom lower model)
  pure $ case r of
    Left err -> HorizonUnknown Nothing ("solver failed: " <> err)
    Right sol -> case solStatus sol of
      StatusInfeasible -> HorizonInfeasible
      StatusOptimal -> either HorizonCheckFailure HorizonOptimal (planOf sol)
      StatusFeasible -> case planOf sol of
        Left err -> HorizonCheckFailure err
        Right plan -> HorizonUnknown (Just plan) "solver returned a plan without proving it minimal"
      StatusUnknown
        | not (hasIncumbent sol) -> HorizonUnknown Nothing "solver returned unknown with no incumbent"
        | otherwise -> case planOf sol of
            Left _ -> HorizonUnknown Nothing "solver stopped with an incumbent that is not a valid plan"
            Right plan -> HorizonUnknown (Just plan) "solver stopped before proving a minimum"
      other -> HorizonUnknown Nothing ("solver returned " <> T.pack (show other))

-- | The seconds one prefix probe may use, of a search with this budget. A probe is for the proofs that
-- cost next to nothing; a prefix that needs more is left to the one solve of the whole horizon.
probeSlice :: Double -> Double
probeSlice budget = budget / 50

-- | Two-pass driver: establish the minimal completion quarter first ('searchHorizon'), then and only
-- then minimise attempted units at that quarter. The optional budget is a wall-clock cap for the whole
-- search, including every probe and tie-enumeration solve. With a budget each probe gets its
-- 'probeSlice' and the solve of the whole horizon gets what is left; without one a probe runs until it
-- settles its prefix.
solveIterativeWithBudget :: Maybe Double -> SolverEngine -> Problem -> IO SolveResult
solveIterativeWithBudget budget engine prob = do
  deadline <- deadlineFrom budget
  let n = length (probTerms prob)
      probe k = do
        sliceEnd <- deadlineFrom (probeSlice <$> budget)
        checkHorizon (min <$> sliceEnd <*> deadline) engine prob k
      whole lower = checkHorizonFrom lower deadline engine prob n
  answer <- searchHorizon probe whole n
  outcome <- case answer of
    HorizonFailure err -> pure (SolverFailure err)
    HorizonsProven plan -> finishProven deadline engine prob plan
    HorizonsCandidate plan lower reason ->
      pure (validateOutcome prob (FeasibleNotProvenOptimal plan
        (OptimalityBounds (Just lower) Nothing reason)))
    HorizonsInfeasible -> pure (ProvenInfeasible ["no plan within the horizon meets every requirement"])
    HorizonsUnknown reason -> pure (Unknown reason)
  pure SolveResult
    { srModelKind = probModelKind prob
    , srAssumptions = probAssumptions prob
    , srOutcome = outcome
    }

solveIterativeWith :: SolverEngine -> Problem -> IO SolveResult
solveIterativeWith = solveIterativeWithBudget Nothing

finishProven :: Maybe UTCTime -> SolverEngine -> Problem -> PlanSolution -> IO SolveOutcome
finishProven deadline engine prob incumbent = do
  let c = solCompletionQuarter incumbent
      model = buildModelOn (take c (probTerms prob)) prob
      fallback reason = validateOutcome prob
        (FeasibleNotProvenOptimal incumbent (OptimalityBounds (Just c) Nothing reason))
  r <- runSolverSafeEngineAt deadline engine (pass2Problem prob model c)
  case r of
    Left err -> pure (fallback ("phase 2 solver failed: " <> err))
    Right sol -> case solStatus sol of
      StatusInfeasible -> pure (fallback "phase 2 model is infeasible after phase 1 proved a plan")
      StatusOptimal -> case reconstructSolution prob model sol of
        Left err -> pure (SolverFailure err)
        Right main
          | solCompletionQuarter main /= c ->
              pure (SolverFailure "phase 2 plan completion differs from the proven horizon")
          | otherwise -> do
              let ustar = unitsOfSolution prob model sol
              tiesE <- enumerateTies deadline engine prob model c ustar sol
              case tiesE of
                Left err -> pure (SolverFailure err)
                Right tieSols -> case traverse (reconstructSolution prob model) tieSols of
                  Left err -> pure (SolverFailure err)
                  Right ties ->
                    let unique = dedupPlans ties
                        wrong = [p | p <- unique
                                   , (solCompletionQuarter p, solAttemptedUnits p) /= (c, HalfUnits ustar)]
                    in case [e | p <- unique, Left e <- [checkPlan prob p]] of
                         (e : _) -> pure (SolverFailure e)
                         [] -> case wrong of
                           (_ : _) -> pure (SolverFailure "a tie does not have the proven optimum")
                           [] -> pure (validateOutcome prob (ProvenOptimal main unique))
      _ -> case reconstructSolution prob model sol of
        Right main
          | hasIncumbent sol
          , solCompletionQuarter main == c
          , checkPlan prob main == Right () ->
              pure (validateOutcome prob (FeasibleNotProvenOptimal main
                (OptimalityBounds (Just c) Nothing "phase 2 stopped before proving minimal units")))
        _ -> pure (fallback "phase 2 stopped before proving minimal units")

cbcBackend :: SolverBackend
cbcBackend = cbcBackendWith defaultCbcConfig

cbcBackendWith :: CbcConfig -> SolverBackend
cbcBackendWith cfg = SolverBackend "cbc" (solveIterativeWith (EngineCbc cfg))

lpSolveIterativeBackend :: SolverBackend
lpSolveIterativeBackend = SolverBackend "lp_solve-iterative" (solveIterativeWith (EngineLpSolve defaultLpSolveConfig))

solveProblemWith :: LpSolveConfig -> Problem -> IO SolveResult
solveProblemWith cfg prob = do
  let model = buildModel prob
  r <- try (run cfg prob model) :: IO (Either SomeException SolveOutcome)
  pure SolveResult
    { srModelKind = probModelKind prob
    , srAssumptions = probAssumptions prob
    , srOutcome = case r of
        Left e -> Unknown ("solver failed: " <> T.pack (show e))
        Right outcome -> outcome
    }

run :: LpSolveConfig -> Problem -> Model -> IO SolveOutcome
run cfg prob model = do
  r1 <- runSolverSafe cfg (pass1Problem model)
  case r1 of
    Left err -> pure (Unknown ("solver failed: " <> err))
    Right s1 -> case solStatus s1 of
      StatusInfeasible -> pure (ProvenInfeasible ["no plan within the horizon meets every requirement"])
      StatusOptimal -> do
        let tstar = tFromSolution model s1
        r2 <- runSolverSafe cfg (pass2Problem prob model tstar)
        case r2 of
          Left err -> pure (Unknown ("solver failed: " <> err))
          Right s2 -> case solStatus s2 of
            StatusInfeasible -> pure (SolverFailure "pass 1 proved a completion quarter that pass 2 cannot attain")
            StatusOptimal -> do
              case reconstructSolution prob model s2 of
                Left err -> pure (SolverFailure err)
                Right main
                  | solCompletionQuarter main /= tstar ->
                      pure (SolverFailure "the solved completion quarter does not match the plan")
                  | otherwise -> do
                      let ustar = unitsOfSolution prob model s2
                      tiesE <- enumerateTies Nothing (EngineLpSolve cfg) prob model tstar ustar s2
                      case tiesE of
                        Left err -> pure (SolverFailure err)
                        Right tiesSol -> case traverse (reconstructSolution prob model) tiesSol of
                          Left err -> pure (SolverFailure err)
                          Right ties ->
                            let unique = dedupPlans ties
                                wrong = [p | p <- unique
                                           , (solCompletionQuarter p, solAttemptedUnits p) /= (tstar, HalfUnits ustar)]
                            in case [e | p <- unique, Left e <- [checkPlan prob p]] of
                                 (e : _) -> pure (SolverFailure e)
                                 [] -> case wrong of
                                   (_ : _) -> pure (SolverFailure "a tie does not have the proven optimum")
                                   [] -> pure (validateOutcome prob (ProvenOptimal main unique))
            StatusFeasible -> feasibleOutcome prob model s2 "pass 2 returned a feasible solution without proving optimality"
            StatusUnknown -> stoppedOutcome prob model s2 "pass 2 stopped before proving optimality"
            _ -> pure (Unknown "pass 2 returned an unexpected solver status")
      StatusFeasible -> feasibleOutcome prob model s1 "pass 1 returned a feasible solution without proving optimality"
      StatusUnknown -> stoppedOutcome prob model s1 "pass 1 stopped before proving optimality"
      _ -> pure (Unknown "pass 1 returned an unexpected solver status")

feasibleOutcome :: Problem -> Model -> MIP.Solution Scientific -> Text -> IO SolveOutcome
feasibleOutcome prob model sol reason = case reconstructSolution prob model sol of
  Left err -> pure (SolverFailure err)
  Right plan -> pure (validateOutcome prob
    (FeasibleNotProvenOptimal plan (OptimalityBounds Nothing Nothing reason)))

stoppedOutcome :: Problem -> Model -> MIP.Solution Scientific -> Text -> IO SolveOutcome
stoppedOutcome prob model sol reason
  | not (hasIncumbent sol) = pure (Unknown reason)
  | otherwise = case reconstructSolution prob model sol of
      Left _ -> pure (Unknown reason)
      Right plan -> case checkPlan prob plan of
        Left _ -> pure (Unknown reason)
        Right () -> pure (validateOutcome prob
          (FeasibleNotProvenOptimal plan (OptimalityBounds Nothing Nothing reason)))
