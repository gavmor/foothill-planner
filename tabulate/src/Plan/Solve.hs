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
  , SolverEngine (..)
  , Model (..)
  , buildModel, buildModelOn
  , modelSize
  , solveProblemWith
  , HorizonCheck (..), HorizonAnswer (..)
  , checkHorizon, searchHorizons, horizonSlice, softLimit, solveIterativeWith, solveIterativeWithBudget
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

data SolverEngine
  = EngineLpSolve LpSolveConfig
  | EngineCbc CbcConfig
  deriving (Eq, Show)

-- | The external command used to enforce a hard wall-clock limit. GNU coreutils' @timeout@ kills the
-- child; MIP's own solver time limits are advisory, and CBC can overshoot its @sec@ substantially.
hardTimeoutCommand :: FilePath
hardTimeoutCommand = "timeout"

engineTimeLimit :: SolverEngine -> Maybe Double
engineTimeLimit (EngineLpSolve cfg) = lpTimeLimitSeconds cfg
engineTimeLimit (EngineCbc cfg) = cbcTimeLimitSeconds cfg

setEngineTimeLimit :: Maybe Double -> SolverEngine -> SolverEngine
setEngineTimeLimit limit (EngineLpSolve cfg) = EngineLpSolve cfg {lpTimeLimitSeconds = limit}
setEngineTimeLimit limit (EngineCbc cfg) = EngineCbc cfg {cbcTimeLimitSeconds = limit}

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
          [ takeOnce, capCons, prereqCons, coreqCons, barCons, sectionCons, conflictCons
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
  let base = cbc {cbcPath = cbcSolverCommand cfg, cbcArgs = cbcSolverArgs cfg}
      solver = case hard of
        Nothing -> base
        Just sec -> base
          { cbcPath = hardTimeoutCommand
          , cbcArgs = [showSeconds sec, cbcSolverCommand cfg] ++ cbcSolverArgs cfg
          }
  in solve solver (MIP.def {solveTimeLimit = cbcTimeLimitSeconds cfg}) p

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


-- Iterative horizon -----------------------------------------------------------------------------------

-- | What one prefix horizon proved. An unknown answer may still carry a feasible incumbent.
data HorizonCheck
  = HorizonInfeasible
  | HorizonFeasible PlanSolution
  | HorizonUnknown (Maybe PlanSolution) Text
  | HorizonCheckFailure Text
  deriving (Eq, Show)

data HorizonAnswer
  = HorizonsProven PlanSolution
  | HorizonsCandidate PlanSolution Int Text
  | HorizonsInfeasible
  | HorizonsUnknown Text
  | HorizonFailure Text
  deriving (Eq, Show)

data SearchState = SearchState
  { ssLower :: Int
  , ssCandidate :: Maybe PlanSolution
  , ssChecked :: M.Map Int HorizonCheck
  , ssUnknownReasons :: [Text]
  , ssResume :: Maybe Int   -- ^ where the ascending pass continues if the probe of the longest horizon finds no plan
  }

-- | Search prefix horizons. The invariant is that every horizon below 'ssLower' is proven infeasible;
-- a feasible plan at completion @c@ is proven minimal only when @c - 1@ is below that bound or is itself
-- checked infeasible. A feasible plan may finish earlier than the horizon it was found in.
--
-- Horizons are tried shortest first. The first one the solver cannot settle is where proofs get hard, and
-- the horizons just above it are usually as hard, so the search then probes the longest horizon once: any
-- plan found there bounds the answer from above, and the proven prefix bounds it from below. If the probe
-- finds no plan, the ascending pass resumes where it left off.
searchHorizons :: (Int -> IO HorizonCheck) -> Int -> IO HorizonAnswer
searchHorizons check n = go 0 (SearchState 0 Nothing M.empty [] Nothing)
  where
    go k st
      | k > n = finish st
      | k < ssLower st = go (ssLower st) st
      | otherwise = case M.lookup k (ssChecked st) of
          Just hc -> step k hc st
          Nothing -> do
            hc <- check k
            let st' = st { ssChecked = M.insert k hc (ssChecked st) }
            step k hc st'

    step _ (HorizonCheckFailure err) _ = pure (HorizonFailure err)
    step k HorizonInfeasible st = case ssCandidate st of
      Just c | solCompletionQuarter c <= k ->
        pure (HorizonFailure "an infeasible horizon contradicts a feasible incumbent")
      _ ->
        let st' = st { ssLower = max (ssLower st) (k + 1) }
        in case ssCandidate st' of
             Just c
               | solCompletionQuarter c == ssLower st' -> pure (HorizonsProven c)
               | solCompletionQuarter c < ssLower st' ->
                   pure (HorizonFailure "a feasible plan contradicts a proven infeasible horizon")
             _ -> go (k + 1) st'
    step _ (HorizonFeasible plan) st = candidateStep plan st
    step k (HorizonUnknown mplan reason) st = case mplan of
      Just plan -> candidateStep plan st { ssUnknownReasons = reason : ssUnknownReasons st }
      Nothing -> case ssCandidate st of
        Just c
          | solCompletionQuarter c - 1 == k ->
              pure (HorizonsCandidate c (ssLower st) (horizonUnknown (k + 1) reason))
          | k >= solCompletionQuarter c -> candidateStep c st
        _ ->
          let st' = st { ssUnknownReasons = reason : ssUnknownReasons st }
          in case ssResume st' of
               _ | k < n, not (n `M.member` ssChecked st') -> go n st' { ssResume = Just (k + 1) }
               Just resume | k == n -> go resume st' { ssResume = Nothing }
               _ -> go (k + 1) st'

    candidateStep plan st =
      let planK = solCompletionQuarter plan
          c = case ssCandidate st of
                Nothing -> planK
                Just old -> min planK (solCompletionQuarter old)
          cand = case ssCandidate st of
                   Nothing -> plan
                   Just old | solCompletionQuarter old <= planK -> old
                            | otherwise -> plan
          st' = st { ssCandidate = Just cand }
      in if c == 0 || c == ssLower st'
           then pure (HorizonsProven cand)
           else if c < ssLower st'
             then pure (HorizonFailure "a feasible plan contradicts a proven infeasible horizon")
             else case M.lookup (c - 1) (ssChecked st') of
             Just HorizonInfeasible -> pure (HorizonsProven cand)
             Just (HorizonFeasible p)
               | solCompletionQuarter p >= c ->
                   pure (HorizonFailure "a checked sub-horizon plan does not improve the candidate")
               | otherwise -> candidateStep p st'
             Just (HorizonUnknown (Just p) _)
               | solCompletionQuarter p >= c ->
                   pure (HorizonFailure "a checked sub-horizon incumbent does not improve the candidate")
               | otherwise -> candidateStep p st'
             Just (HorizonUnknown Nothing reason) ->
               pure (HorizonsCandidate cand (ssLower st') (horizonUnknown (c - 1) reason))
             Just (HorizonCheckFailure err) -> pure (HorizonFailure err)
             Nothing -> go (c - 1) st'

    finish st = case ssCandidate st of
      Just c
        | solCompletionQuarter c == 0 || solCompletionQuarter c == ssLower st ->
            pure (HorizonsProven c)
        | solCompletionQuarter c < ssLower st ->
            pure (HorizonFailure "a feasible plan contradicts a proven infeasible horizon")
        | otherwise -> case M.lookup (solCompletionQuarter c - 1) (ssChecked st) of
            Just HorizonInfeasible -> pure (HorizonsProven c)
            Just (HorizonFeasible p)
              | solCompletionQuarter p >= solCompletionQuarter c ->
                  pure (HorizonFailure "a checked sub-horizon plan does not improve the candidate")
              | otherwise -> candidateStep p st
            Just (HorizonUnknown (Just p) _)
              | solCompletionQuarter p >= solCompletionQuarter c ->
                  pure (HorizonFailure "a checked sub-horizon incumbent does not improve the candidate")
              | otherwise -> candidateStep p st
            Just (HorizonUnknown Nothing reason) ->
              pure (HorizonsCandidate c (ssLower st) (horizonUnknown (solCompletionQuarter c - 1) reason))
            Just (HorizonCheckFailure err) -> pure (HorizonFailure err)
            Nothing -> go (solCompletionQuarter c - 1) st
      Nothing
        | ssLower st > n -> pure HorizonsInfeasible
        | (reason : _) <- ssUnknownReasons st -> pure (HorizonsUnknown reason)
        | otherwise -> pure HorizonsInfeasible

    horizonUnknown k reason = "horizon " <> T.pack (show k) <> " unknown: " <> reason

-- | Check whether any plan finishes within the first @k@ terms. The model is built for the prefix only;
-- reconstruction still uses the full 'Problem', so the returned plan has the full term list.
checkHorizon :: Maybe UTCTime -> SolverEngine -> Problem -> Int -> IO HorizonCheck
checkHorizon deadline engine prob k = do
  let model = buildModelOn (take k (probTerms prob)) prob
      classify sol = case reconstructSolution prob model sol of
        Left err -> pure (HorizonCheckFailure err)
        Right plan
          | solCompletionQuarter plan > k ->
              pure (HorizonCheckFailure "a plan claims a completion beyond its horizon")
          | otherwise -> case checkPlan prob plan of
              Left err -> pure (HorizonCheckFailure err)
              Right () -> pure (HorizonFeasible plan)
  r <- runSolverSafeEngineAt deadline engine (pass1Problem model)
  case r of
    Left err -> pure (HorizonUnknown Nothing ("solver failed: " <> err))
    Right sol -> case solStatus sol of
      StatusInfeasible -> pure HorizonInfeasible
      StatusOptimal -> classify sol
      StatusFeasible -> classify sol
      StatusUnknown
        | not (hasIncumbent sol) ->
            pure (HorizonUnknown Nothing "solver returned unknown with no incumbent")
        | otherwise -> case reconstructSolution prob model sol of
            Left _ -> pure (HorizonUnknown Nothing "solver returned an incumbent that cannot be reconstructed")
            Right plan
              | solCompletionQuarter plan > k ->
                  pure (HorizonUnknown Nothing "an incumbent claims a completion beyond its horizon")
              | otherwise -> case checkPlan prob plan of
                  Left _ -> pure (HorizonUnknown Nothing "solver returned an incumbent the validator rejects")
                  Right () -> pure (HorizonUnknown (Just plan) "solver stopped before proving feasibility")
      _ -> pure (HorizonUnknown Nothing ("solver returned " <> T.pack (show (solStatus sol))))

-- | The seconds of the remaining budget one horizon check may use, for a search over horizons @0..n@. The
-- longest horizon may use all of it. A shorter one may use half: a horizon the solver cannot settle then
-- still leaves time to find a plan in a longer one, and the search answers \"by quarter k+1, no sooner than
-- k\" where an unsliced budget would be spent on horizon k and answer nothing.
horizonSlice :: Int -> Int -> Double -> Double
horizonSlice n k remaining
  | k >= n = remaining
  | otherwise = remaining / 2

-- | Two-pass driver over the iterative proof: establish the minimal completion quarter first, then and
-- only then minimise attempted units at that quarter. The optional budget is a wall-clock cap for the
-- whole search, including every horizon check and tie-enumeration solve; each horizon check gets its
-- 'horizonSlice' of what is left.
solveIterativeWithBudget :: Maybe Double -> SolverEngine -> Problem -> IO SolveResult
solveIterativeWithBudget budget engine prob = do
  deadline <- deadlineFrom budget
  let n = length (probTerms prob)
      check k = do
        remaining <- remainingSeconds deadline
        sliceEnd <- deadlineFrom (horizonSlice n k <$> remaining)
        checkHorizon sliceEnd engine prob k
  answer <- searchHorizons check n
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
