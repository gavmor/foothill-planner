-- | Branch-and-bound schedule planner.
--
-- Problem: choose courses (one section each) across several terms so that the weighted number of unmet
-- requirement slots filled is maximal, subject to a per-term unit cap, no meeting-time conflicts, and
-- prerequisites that are held now or planned in an earlier term.
--
-- Search is over (course, term) choices; sections are assigned at each leaf (terms are independent, and a
-- leaf with no conflict-free sections is rejected). Slots are processed from heaviest to lightest; each is
-- filled by an already-chosen course (free), a new course, or skipped. The bound is the current score plus
-- free fills plus a fractional-knapsack relaxation of the remaining slots under the remaining unit capacity.
--
-- Sections the student already holds ('cfgCommitted', see "Commitment") are not searched over. A registered
-- section is in every plan from the start, with its units and its time; a waitlisted one only keeps its
-- time free. The search adds courses around both.
module Planner
  ( Config (..)
  , Pick (..)
  , Fill (..)
  , Plan (..)
  , plan
  , planRolling
  , heldFills
  , unitsWithWaitlist
  , unlockValues
  , slotWeight
  , expand
  , isMajor
  , majorGroup
  , SlotInst (..)
  ) where

import Data.List (partition, sortBy)
import Data.Maybe (fromMaybe, isJust)
import Data.Ord (comparing, Down (..))
import qualified Data.Map.Strict as M
import qualified Data.Set as S

import Commitment
import Prereq
import Requirements
import Schedule

data Config = Config
  { cfgSlots     :: [Slot]               -- requirement slots still unmet + goal slots
  , cfgPrefs     :: Prefs
  , cfgHeld      :: S.Set String         -- codes held now (completed, or assumed equivalent)
  , cfgOfferings :: [[Offering]]         -- per term, in chronological order
  , cfgCommitted :: [(Int, Committed)]   -- sections already held, by 0-based term; outside the terms: ignored
  }

data SlotInst = SlotInst { siSlot :: Slot, siIdx :: Int } deriving (Eq, Show)

data Pick = Pick
  { pkTerm     :: Int
  , pkOffer    :: Offering
  , pkSection  :: Section
  , pkStatus   :: PrereqStatus
  , pkStanding :: Maybe Standing   -- Nothing: the planner chose it; Just: the request stated it
  } deriving (Show)

data Fill = Fill { fiSlot :: SlotInst, fiCourse :: String } deriving (Show)

data Plan = Plan
  { plPicks      :: [Pick]       -- the planner's choices and the registered sections it planned around
  , plFills      :: [Fill]
  , plScore      :: Double
  , plUnits      :: [Double]     -- per term, registered sections included, waitlisted ones not
  , plUnfilled   :: [SlotInst]
  , plWaitlisted :: [Pick]       -- stated waitlists: in no other field; only their times were kept free
  } deriving (Show)

-- | Each term's units if every waitlisted seat in it opens.
unitsWithWaitlist :: Plan -> [Double]
unitsWithWaitlist p =
  [ u + sum [fromRational (ofUnits (pkOffer k)) | k <- plWaitlisted p, pkTerm k == t]
  | (t, u) <- zip [0 ..] (plUnits p) ]

slotWeight :: Prefs -> Slot -> Double
slotWeight prefs s = case slWeight s of
  Just w -> w
  Nothing -> fromMaybe 1 (lookup (slGroup s) (pWeights prefs))

-- | Plan a term at a time: look @window@ terms ahead, keep only the first term's picks, count what they earn
-- as held and what they fill as done, and plan again from the next term. The exact search is exponential in
-- the number of terms, so this is how a longer horizon is planned. When the window covers every term it is
-- just 'plan'.
planRolling :: Int -> Config -> Plan
planRolling window cfg
  | n <= window = plan cfg
  | otherwise = finish (go 0 (cfgHeld cfg) (cfgSlots cfg) [] [] [] [])
  where
    n = length (cfgOfferings cfg)
    prefs = cfgPrefs cfg
    committedFrom t = [tc | tc@(t', _) <- cfgCommitted cfg, t' >= t, t' < n]
    go t held slots picks fills units waits
      | t >= n = (picks, fills, units, slots, waits)
      -- with nothing left to fill, the terms that hold a commitment are still planned, to carry it
      | null slots, null (committedFrom t) = (picks, fills, units ++ replicate (n - t) 0, slots, waits)
      | otherwise =
          let -- a course already planned is not offered again: nobody takes it twice
              ahead = [filter ((`S.notMember` held) . ofId) offs | offs <- take window (drop t (cfgOfferings cfg))]
              sub = plan cfg { cfgSlots = slots, cfgHeld = held, cfgOfferings = ahead
                             , cfgCommitted = [(t' - t, c) | (t', c) <- committedFrom t] }
              now = [k | k <- plPicks sub, pkTerm k == 0]
              waitNow = [k { pkTerm = t } | k <- plWaitlisted sub, pkTerm k == 0]
              ids = map (ofId . pkOffer) now
              done = [f | f <- plFills sub, fiCourse f `elem` ids]
              doneCount s = length [() | f <- done, slId (siSlot (fiSlot f)) == slId s]
              slots' = [s { slCount = slCount s - doneCount s } | s <- slots, slCount s - doneCount s > 0]
              unitsNow = sum [fromRational (ofUnits (pkOffer k)) | k <- now]
          in go (t + 1) (S.union held (S.fromList ids)) slots' (picks ++ [k { pkTerm = t } | k <- now]) (fills ++ done) (units ++ [unitsNow]) (waits ++ waitNow)
    finish (picks, fills, units, slots, waits) = Plan
      { plPicks = picks, plFills = fills
      , plScore = sum [slotWeight prefs (siSlot (fiSlot f)) | f <- fills]
      , plUnits = units, plUnfilled = expand prefs slots, plWaitlisted = waits }

expand :: Prefs -> [Slot] -> [SlotInst]
expand prefs slots =
  sortBy (comparing (\si -> (Down (slotWeight prefs (siSlot si)), slId (siSlot si), siIdx si)))
    [SlotInst s i | s <- slots, i <- [1 .. slCount s]]

subjectOf :: String -> String
subjectOf = unwords . init . words

-- | The one group name that means "this requirement belongs to the programme", whichever programme
-- that is. Both sources of slots write it: 'Ingest.Catalog' for a catalog programme and
-- 'Ingest.Audit' for the major the audit describes.
majorGroup :: String
majorGroup = "major"

isMajor :: Slot -> Bool
isMajor s = slGroup s == majorGroup

isLab :: Slot -> Bool
isLab s = slId s == "5-lab"

-- | A course chosen for a term, section still open -- unless the student is already registered in one.
data CPick = CPick { cpTerm :: Int, cpOffer :: Offering, cpStatus :: PrereqStatus, cpPinned :: Maybe Section }

-- | Every section the student holds a place in in a term, whatever the standing: its time is taken.
busyIn :: Config -> Int -> [Section]
busyIn cfg t = [cdSection c | (t', c) <- cfgCommitted cfg, t' == t]

-- | The sections of a course the search may still choose in a term: open, and clear of every held one.
freeSections :: [Section] -> Offering -> [Section]
freeSections busy = filter (\s -> not (any (sectionsConflict s) busy)) . openSections

data St = St
  { stPicks :: [CPick]
  , stFills :: [Fill]
  , stScore :: Double
  , stUnits :: [Double]
  }

-- | How much a section is liked, as a penalty: a waitlist, each day on campus, each start before nine.
-- A section's last seats are the first to go, so one with fewer than 'scarceBelow' left loses a share
-- of the waitlist penalty, all of it at none: an open section is never ranked below a waitlist for its
-- seats, and a nearly full one never outranks a roomy one for meeting a day less. A section whose
-- seats are not printed is not penalised for them.
sectionPref :: Section -> Double
sectionPref sec =
  negate (max waitlist scarcity)
    - 0.05 * fromIntegral (length (daysOf sec))
    - 0.02 * fromIntegral (length [() | m <- secMeetings sec, Just (a, _) <- [mTime m], a < 9 * 60])
  where
    waitlistPenalty = 0.3
    waitlist = if secStatus sec == "Waitlist" then waitlistPenalty else 0
    scarcity = case openSeats sec of
      Just n | n < scarceBelow -> waitlistPenalty * fromIntegral (scarceBelow - n) / fromIntegral scarceBelow
      _ -> 0

-- | Open seats below which a section counts as nearly full.
scarceBelow :: Int
scarceBelow = 5

openSections :: Offering -> [Section]
openSections = filter ((/= "Closed") . secStatus) . ofSections

-- | Candidate (term, course) choices for a slot.
options :: Config -> Slot -> [CPick]
options cfg s
  | slGroup s == "ge" = take geBeam (sortBy (comparing rank) opts)   -- heuristic: GE electives (low weight) keep only their best-ranked options
  | otherwise = opts
  where
    geBeam = 6
    -- a class that can meet several requirements ranks first: it saves a class, so it must not be cut
    cover o = length [() | s' <- cfgSlots cfg, ofId (cpOffer o) `elem` slCodes s']
    rank o = (checkPenalty (cpStatus o), negate (cover o), ofUnits (cpOffer o), cpTerm o)
    opts =
      [ CPick t off st Nothing
      | (t, offs) <- zip [0 ..] (cfgOfferings cfg)
      , off <- offs
      , ofId off `elem` slCodes s
      , ofUnits off > 0
      , ofId off `notElem` waitlisted t   -- a place on its waitlist is held already: not planned again that term
      , not (null (freeSections (busyIn cfg t) off))
      , Just st <- [viable t off]
      ]
    waitlisted t = [ofId (cdOffer c) | (t', c) <- cfgCommitted cfg, t' == t, cdStanding c == Waitlisted]
    earlier t = S.fromList [ofId o | ts <- take t (cfgOfferings cfg), o <- ts]
    viable t off = case prereqStatus (cfgHeld cfg) (ofPrereq off) of
      PrOK -> Just PrOK
      c@(PrCheck _) -> Just c
      u@(PrUnmet need)
        | any (`S.member` earlier t) need -> Just u   -- may become satisfiable by an earlier pick; checked at the leaf
        | otherwise -> Nothing

checkPenalty :: PrereqStatus -> Double
checkPenalty (PrCheck _) = 0.5   -- placement / audition / prose: unavoidable but flagged
checkPenalty (PrUnmet _) = 0.1
checkPenalty PrOK = 0

-- | Best conflict-free section assignment for the courses in one term, clear of the sections already held
-- there; Nothing if none exists. A pinned pick keeps its section and is never a reason to fail: two
-- registered sections that overlap are the student's to resolve, and are reported, not planned away.
assignTerm :: [Section] -> [CPick] -> Maybe ([Pick], Double)
assignTerm busy picks = fmap withPinned (go (sortBy (comparing (length . sectionsOf)) free) [] 0 Nothing)
  where
    (pinned, free) = partition (isJust . cpPinned) picks
    kept = [Pick (cpTerm p) (cpOffer p) sec (cpStatus p) (Just Registered) | p <- pinned, Just sec <- [cpPinned p]]
    withPinned (chosen, score) = (kept ++ chosen, score)
    sectionsOf = freeSections busy . cpOffer
    go [] chosen acc best = case best of
      Just (_, b) | b >= acc -> best
      _ -> Just (reverse chosen, acc)
    go (p : ps) chosen acc best = foldl' try best cands
      where
        -- the first of equally liked sections is kept, so among those the one with most seats leads
        cands = sortBy (comparing (\sec -> (Down (sectionPref sec), Down (openSeats sec)))) (sectionsOf p)
        optimistic = acc + sum [maximum (map sectionPref (sectionsOf q)) | q <- ps, not (null (sectionsOf q))]
        try b sec
          | maybe False ((>= optimistic + sectionPref sec) . snd) b = b
          | any (\q -> sectionsConflict (pkSection q) sec) chosen = b
          | otherwise = go ps (Pick (cpTerm p) (cpOffer p) sec (cpStatus p) Nothing : chosen) (acc + sectionPref sec) b

-- | Fractional knapsack: value/weight items under capacity.
knapsack :: Double -> [(Double, Double)] -> Double
knapsack cap items = go cap (sortBy (comparing (\(v, w) -> Down (v / max 1e-9 w))) items) 0
  where
    go c xs acc
      | c <= 1e-9 = acc
      | otherwise = case xs of
          [] -> acc
          ((v, w) : rest)
            | w <= c -> go (c - w) rest (acc + v)
            | otherwise -> acc + v * c / w

-- | Unlock value: a course that is a (transitive) prerequisite of an unmet major slot earns a fraction of
-- that slot's weight, so a two-term horizon still starts long chains (e.g. 48C -> 1A -> 1B -> 1C -> 1D).
-- A prerequisite that a held or registered course already meets unlocks nothing more: its other
-- alternatives are no step toward the slot, so "MATH 47 or MATH 48C" earns MATH 47 nothing once 48C is in hand.
unlockValues :: Config -> M.Map String Double
unlockValues cfg = M.fromListWith (+)
  [ (x, 0.3 * slotWeight (cfgPrefs cfg) s * fromIntegral (slCount s))
  | s <- cfgSlots cfg, isMajor s
  , x <- S.toList (S.unions (map transDeps (slCodes s))) ]
  where
    offerById = M.fromList [(ofId o, o) | ts <- cfgOfferings cfg, o <- ts]
    inHand = S.union (cfgHeld cfg) (S.fromList [ofId (cdOffer c) | (_, c) <- cfgCommitted cfg, cdStanding c == Registered])
    directDeps c = concat
      [ cs | o <- maybe [] pure (M.lookup c offerById), cl <- clauses (ofPrereq o)
      , let cs = codesIn cl, not (any (`S.member` inHand) cs) ]
    transDeps c = walk S.empty (directDeps c)
    walk seen [] = seen
    walk seen (x : xs)
      | x `S.member` seen = walk seen xs
      | otherwise = walk (S.insert x seen) (directDeps x ++ xs)

-- | The slots the registered sections fill by themselves, as 'plan' credits them: the plan with
-- nothing offered to add. A waitlisted section fills none.
heldFills :: Config -> [Fill]
heldFills cfg = plFills (plan cfg { cfgOfferings = map (const []) (cfgOfferings cfg) })

plan :: Config -> Plan
plan cfg = finish (phase2 (go priority start Nothing))
  where
    -- What the student already holds. A registered section starts in the plan: its units are in the term's
    -- load, it can fill slots for free, and it counts as completed for later terms.
    committed = [tc | tc@(t, _) <- cfgCommitted cfg, t >= 0, t < nTerms]
    registered = [(t, c) | (t, c) <- committed, cdStanding c == Registered]
    start = St
      [CPick t (cdOffer c) (prereqStatus (cfgHeld cfg) (ofPrereq (cdOffer c))) (Just (cdSection c)) | (t, c) <- registered]
      [] 0
      [sum [fromRational (ofUnits (cdOffer c)) | (t', c) <- registered, t' == t] | t <- [0 .. nTerms - 1]]
    -- Two phases, by lexicographic priority: first everything except General Education electives
    -- (writing, math, majors, goals), then the GE slots, which may be filled for free by phase-1 courses
    -- or by new courses in the capacity that is left. This keeps the weight-2 slots from multiplying the search.
    priority = [i | i <- insts, slGroup (siSlot i) /= "ge"]
    electives = [i | i <- insts, slGroup (siSlot i) == "ge"]
    phase2 Nothing = Nothing
    phase2 (Just (st, _, _)) = go electives st Nothing
    prefs = cfgPrefs cfg
    terms = cfgOfferings cfg
    nTerms = length terms
    insts = expand prefs (cfgSlots cfg)
    cap = pMaxUnits prefs
    unitCost = pUnitCost prefs
    courseCost = pCourseCost prefs
    optsMap = M.fromList [(slId (siSlot si), options cfg (siSlot si)) | si <- insts]
    optsOf s = fromMaybe [] (M.lookup (slId s) optsMap)
    minUnitsMap = M.map (\os -> if null os then Nothing else Just (minimum [fromRational (ofUnits (cpOffer o)) | o <- os])) optsMap
    minUnitsOf s = fromMaybe Nothing (M.lookup (slId s) minUnitsMap)
    earlyBonus w t = 0.02 * w * fromIntegral (nTerms - 1 - t)

    -- Unlock value: see 'unlockValues'.
    unlockMap = unlockValues cfg
    unlockOf c = M.findWithDefault 0 c unlockMap
    unlockDesc = sortBy (comparing Down) (M.elems unlockMap)   -- distinct courses earn distinct bonuses, so k more picks earn at most the top k

    finish Nothing = Plan [] [] 0 (replicate nTerms 0) insts (waitlistedAfter [])
    finish (Just (st, picks, total)) = Plan
      { plPicks = sortBy (comparing pkTerm) picks
      , plFills = reverse (stFills st)
      , plScore = total
      , plUnits = stUnits st
      , plUnfilled = [si | si <- insts, not (any ((== si) . fiSlot) (stFills st))]
      , plWaitlisted = waitlistedAfter picks
      }
    -- A waitlisted section, with its prerequisite read against what is held and what the plan takes earlier.
    waitlistedAfter picks =
      [ Pick t (cdOffer c) (cdSection c) (prereqStatus before (ofPrereq (cdOffer c))) (Just Waitlisted)
      | (t, c) <- committed, cdStanding c == Waitlisted
      , let before = S.union (cfgHeld cfg) (S.fromList [ofId (pkOffer k) | k <- picks, pkTerm k < t]) ]

    -- A course may fill at most one GE-class slot (lab exempt) and one major slot; with double counting
    -- off it may fill only one slot overall. Multi-count slots with distinct_subjects need different subjects.
    allowed st si course =
      let s = siSlot si
          mine = [fiSlot f | f <- stFills st, fiCourse f == course]
          sameClass = [x | x <- mine, isMajor (siSlot x) == isMajor s, not (isLab (siSlot x))]
          anyOther = [x | x <- mine, not (isLab (siSlot x)), not (isLab s)]
          distinctOk = not (slDistinct s) ||
            all (\f -> subjectOf (fiCourse f) /= subjectOf course) [f | f <- stFills st, slId (siSlot (fiSlot f)) == slId s]
      in distinctOk && (isLab s || (null sameClass && (pDoubleCount prefs || null anyOther)))

    heldBefore picks t = S.union (cfgHeld cfg) (S.fromList [ofId (cpOffer q) | q <- picks, cpTerm q < t])
    heldThrough picks t = S.union (cfgHeld cfg) (S.fromList [ofId (cpOffer q) | q <- picks, cpTerm q <= t])

    -- Re-evaluate every pick against what is held plus what the plan completes in earlier terms.
    -- Reject a plan that needs a prerequisite no earlier term supplies, including one that only
    -- appears in the same or a later term (e.g. ENGL C1003 planned alongside ENGL C1000), and
    -- corequisites that are neither held nor taken by the end of the same term.
    settle picks = traverse one picks
      where
        one p =
          let o = cpOffer p
              st = prereqStatus (heldBefore picks (cpTerm p)) (ofPrereq o)
              laterNeed = [c | c <- codesIn (ofPrereq o), c `elem` [ofId (cpOffer q) | q <- picks, cpTerm q >= cpTerm p]]
              coNeed = codesIn (ofCoreq o)
              coOk = null coNeed || any (`S.member` heldThrough picks (cpTerm p)) coNeed
          in case st of
               -- a registration is a fact: its prerequisite is reported with the pick, never enforced
               _ | isJust (cpPinned p) -> Just p { cpStatus = st }
               PrUnmet _ -> Nothing
               PrCheck _ | not (null laterNeed) -> Nothing
               _ | not coOk -> Nothing
               _ -> Just p { cpStatus = st }

    bound remaining st =
      let remCap = sum [max 0 (cap - u) | u <- stUnits st]
          pickedIds = [ofId (cpOffer p) | p <- stPicks st]
          free i = any (`elem` slCodes (siSlot i)) pickedIds
          -- a slot a registered course fills earns its term's early bonus too; the first term's is the most
          freeFactor = if null registered then 1 else 1 + 0.02 * fromIntegral (nTerms - 1)
          freeW = sum [slotWeight prefs (siSlot i) * freeFactor | i <- remaining, free i]
          items = [ (slotWeight prefs (siSlot i) * (1 + 0.02 * fromIntegral (nTerms - 1)), u)
                  | i <- remaining, not (free i), Just u <- [minUnitsOf (siSlot i)] ]
      in stScore st + freeW + knapsack remCap items + sum (take (length items) unlockDesc)

    -- The prerequisite penalties the search charged: a pinned pick was not chosen, so it carries none.
    penalties ps = sum [checkPenalty (cpStatus p) | p <- ps, not (isJust (cpPinned p))]

    -- Leaf: settle prerequisites, assign sections per term; keep the better total.
    leaf st best
      | maybe False (\(_, _, b) -> stScore st + penalties (stPicks st) <= b) best = best   -- cannot beat best even if every penalty vanishes
      | otherwise = case settle (stPicks st) of
      Nothing -> best
      Just settled -> case traverse (\t -> assignTerm (busyIn cfg t) [p | p <- settled, cpTerm p == t]) [0 .. nTerms - 1] of
          Nothing -> best
          Just rs ->
            let picks = concatMap fst rs
                -- pick penalties were charged on the optimistic status; re-charge on the settled one
                adjust = penalties (stPicks st) - penalties settled
                total = stScore st + adjust + sum (map snd rs)
            in case best of
                 Just (_, _, b) | b >= total -> best
                 _ -> Just (st, picks, total)

    go [] st best = leaf st best
    go (si : rest) st best
      | maybe False (\(_, _, b) -> bound (si : rest) st <= b) best = best
      | otherwise = skipIt (foldl' newPick (foldl' reuse best reusable) newOpts)
      where
        s = siSlot si
        w = slotWeight prefs s
        pickedIds = [ofId (cpOffer p) | p <- stPicks st]
        reusable = [c | c <- pickedIds, c `elem` slCodes s, allowed st si c]
        -- A registered course was never a new pick, so the slot it fills is credited with its term here:
        -- otherwise a second course taken early for the same slot would outscore the one already in hand.
        registeredBonus c = sum (take 1 [earlyBonus w (cpTerm p) | p <- stPicks st, ofId (cpOffer p) == c, isJust (cpPinned p)])
        reuse b c = go rest st { stFills = Fill si c : stFills st, stScore = stScore st + w + registeredBonus c } b
        newOpts = sortBy (comparing (\o -> (checkPenalty (cpStatus o), cpTerm o)))
          [ o | o <- optsOf s
          , ofId (cpOffer o) `notElem` pickedIds
          , stUnits st !! cpTerm o + fromRational (ofUnits (cpOffer o)) <= cap + 1e-9
          , allowed st si (ofId (cpOffer o))
          ]
        newPick b o =
          let u = fromRational (ofUnits (cpOffer o))
              st' = st { stPicks = o : stPicks st
                       , stFills = Fill si (ofId (cpOffer o)) : stFills st
                       , stScore = stScore st + w - unitCost * u - courseCost - checkPenalty (cpStatus o) + earlyBonus w (cpTerm o) + unlockOf (ofId (cpOffer o))
                       , stUnits = [if i == cpTerm o then x + u else x | (i, x) <- zip [0 ..] (stUnits st)]
                       }
          in go rest st' b
        skipIt b = go rest st b
