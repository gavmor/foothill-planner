{-# LANGUAGE OverloadedStrings #-}
-- | Exhaustive reference solver for small 'Problem's: every course is either skipped or placed in one
-- offered term (and section), every placement is checked, and the plans with the fewest quarters and
-- then the fewest attempted units are returned, ties included. Its checks are written here, not shared
-- with "Plan.Validate", so the two can catch each other's mistakes.
module PlanOracle
  ( solveOracle
  ) where

import Data.List (subsequences)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust)
import Data.Set (Set)
import qualified Data.Set as S

import Plan.Facts
import Plan.IR

-- | A course placed in a term (1-based) and, where the term has sections, a CRN.
type Placement = (CourseId, Int, Maybe Crn)

data Acc = Acc
  { accLeaves :: Int
  , accStopped :: Bool
  , accBest :: Maybe ((Int, HalfUnits), [PlanSolution])
  }

-- | Solve exhaustively; with @Just n@, stop after examining @n@ complete placements.
solveOracle :: Maybe Int -> Problem -> SolveResult
solveOracle limit prob = SolveResult (probModelKind prob) (probAssumptions prob) outcome
  where
    terms = zip [1 ..] (probTerms prob)
    final = search (S.toList (probPlannable prob)) M.empty [] (Acc 0 False Nothing)
    outcome = case (accStopped final, accBest final) of
      (False, Just (_, s : ties)) -> ProvenOptimal s ties
      (False, _) -> ProvenInfeasible ["no plan within the horizon meets every requirement"]
      (True, Just (_, s : _)) -> FeasibleNotProvenOptimal s (OptimalityBounds Nothing Nothing "step limit reached")
      (True, _) -> Unknown "step limit reached before any feasible plan"

    options c =
      [ (c, i, crn)
      | (i, t) <- terms
      , crn <- case M.lookup t (probOfferings prob) of
          Just (CourseProjected offered) | c `M.member` offered -> [Nothing]
          Just (SectionConstrained secs _) -> map (Just . secCrn) (M.findWithDefault [] c secs)
          _ -> []
      ] ++ [(c, 0, Nothing)]   -- term 0: not taken

    attempted c = fromMaybe 0 (M.lookup c (probAttemptedUnits prob))
    capOf i = fromMaybe 0 (M.lookup (snd (terms !! (i - 1))) (probTermCaps prob))

    search :: [CourseId] -> M.Map Int HalfUnits -> [Placement] -> Acc -> Acc
    search _ _ _ acc | accStopped acc = acc
    search [] _ chosen acc
      | maybe False (accLeaves acc >=) limit = acc { accStopped = True }
      | otherwise =
          let acc' = acc { accLeaves = accLeaves acc + 1 }
          in case evaluate prob terms chosen of
               Nothing -> acc'
               Just sol -> acc' { accBest = better (key sol) sol (accBest acc') }
    search (c : cs) loads chosen acc = foldl' place acc (options c)
      where
        place a p@(_, i, _)
          | i == 0 = search cs loads chosen a
          | load > capOf i = a
          | otherwise = search cs (M.insert i load loads) (p : chosen) a
          where load = M.findWithDefault 0 i loads + attempted c

    key sol = (solCompletionQuarter sol, solAttemptedUnits sol)
    better k sol Nothing = Just (k, [sol])
    better k sol cur@(Just (bk, sols))
      | k < bk = Just (k, [sol])
      | k == bk = Just (bk, sols ++ [sol])
      | otherwise = cur

-- | Check one complete placement; the plan it makes, if every constraint holds.
evaluate :: Problem -> [(Int, TermId)] -> [Placement] -> Maybe PlanSolution
evaluate prob terms chosen = do
  mapM_ termOk terms
  slots <- assignSlots prob completed
  floorUnits <- if hasFloor then Just <$> traverse floorOf chosen else Just Nothing
  slack <- allocateSlack (maybe 0 sum floorUnits)
  let course (c, _, crn) = PlannedCourse c crn (unit probAttemptedUnits c) (unit probEarnedUnits c)
                             (if hasFloor then M.lookup c (probDegreeFloorUnits prob) else Nothing)
      planned = [ PlannedTerm t [course p | p@(_, j, _) <- chosen, j == i] (M.findWithDefault 0 i slack)
                | (i, t) <- terms ]
      used = [i | (i, pt) <- zip [1 ..] planned, not (null (ptCourses pt)) || ptElectiveSlack pt > 0]
      slackTotal = sum (M.elems slack)
  Just PlanSolution
    { solCompletionQuarter = if null used then 0 else maximum used
    , solAttemptedUnits = sum [unit probAttemptedUnits c | (c, _, _) <- chosen] + slackTotal
    , solEarnedUnits = sum [unit probEarnedUnits c | (c, _, _) <- chosen] + slackTotal
    , solDegreeFloorUnits = (+ slackTotal) . sum <$> floorUnits
    , solTerms = planned
    , solSlotAssignments = slots
    }
  where
    held = M.keysSet (probHeld prob)
    completed = held `S.union` S.fromList [c | (c, _, _) <- chosen]
    hasFloor = isJust (probDegreeUnitFloor prob)
    unit f c = fromMaybe 0 (M.lookup c (f prob))
    floorOf (c, _, _) = M.lookup c (probDegreeFloorUnits prob)
    takenIn i = S.fromList [c | (c, j, _) <- chosen, j == i]
    takenBefore i = held `S.union` S.fromList [c | (c, j, _) <- chosen, j < i]

    termOk (i, t) =
      let now = takenIn i
          before = takenBefore i
          prereqsOk c = all (any (`S.member` before)) (M.findWithDefault [] c (probPrereqs prob))
          coreqOk (CqPriorOrConcurrent alts) = any (\a -> a `S.member` before || a `S.member` now) alts
          coreqOk (CqRequireSameTerm alts) = any (`S.member` now) alts
          barred c = any (\b -> b /= c && (b `S.member` before || b `S.member` now))
                         (S.toList (M.findWithDefault S.empty c (probEnrollmentBars prob)))
          crns = [crn | (_, j, Just crn) <- chosen, j == i]
          clash = case M.lookup t (probOfferings prob) of
            Just (SectionConstrained _ conflicts) ->
              or [ canonPair (a, b) `S.member` S.map canonPair conflicts
                 | (k, a) <- zip [0 :: Int ..] crns, b <- drop (k + 1) crns ]
            _ -> False
      in if all (\c -> prereqsOk c && all coreqOk (M.findWithDefault [] c (probCoreqs prob)) && not (barred c)) (S.toList now)
            && not clash
           then Just () else Nothing

    -- Degree-floor shortfall filled with unnamed elective units, earliest quarter first.
    allocateSlack plannedFloor = case probDegreeUnitFloor prob of
      Nothing -> Just M.empty
      Just (need, earned) ->
        let short = max 0 (need - earned - plannedFloor)
            room i t = max 0 (fromMaybe 0 (M.lookup t (probTermCaps prob))
                              - sum [unit probAttemptedUnits c | (c, j, _) <- chosen, j == i])
            fill r [] acc = (r, acc)
            fill r ((i, t) : rest) acc
              | r <= 0 = (0, acc)
              | otherwise = let g = min r (room i t) in fill (r - g) rest (if g > 0 then M.insert i g acc else acc)
            (left, alloc) = fill short terms M.empty
        in if short == 0 then Just M.empty
           else if probAllowSlack prob && left == 0 then Just alloc else Nothing

-- | Some assignment of completed courses to every slot that meets counts, units, subjects and mutex groups.
assignSlots :: Problem -> Set CourseId -> Maybe (M.Map SlotId [CourseId])
assignSlots prob completed = go (probSlots prob) M.empty M.empty
  where
    groups = zip [0 :: Int ..] (probMutexGroups prob)
    go [] _ acc = Just acc
    go (s : rest) used acc = firstJust
      [ go rest (foldl' (\m g -> M.insertWith S.union g (S.fromList sub) m) used gids) (M.insert sid sub acc)
      | sub <- subsequences eligible, valid sub ]
      where
        sid = slotId s
        gids = [g | (g, grp) <- groups, sid `S.member` grp]
        eligible = [ c | c <- S.toList (slotCodes s `S.intersection` completed)
                   , not (subjectOf c `S.member` slotExcludedSubjects s)
                   , not (any (\g -> c `S.member` M.findWithDefault S.empty g used) gids) ]
        grants = [g | g <- probSlotGrants prob, sgSlot g == sid]
        valid sub =
          maybe True (<= length sub + sum (map sgCount grants)) (slotMinCourses s)
            && (not (slotDistinctSubjects s) || distinct (map subjectOf sub))
            && case slotMinUnits s of
                 Nothing -> True
                 Just need -> case traverse (\c -> M.lookup (sid, c) (probSlotUnits prob)) sub of
                   Nothing -> False
                   Just us -> sum us + sum [fromMaybe 0 (sgUnits g) | g <- grants] >= need
    distinct xs = S.size (S.fromList xs) == length xs
    firstJust = foldr (\x r -> maybe r Just x) Nothing
