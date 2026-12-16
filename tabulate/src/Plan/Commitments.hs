{-# LANGUAGE OverloadedStrings #-}
-- | The sections a student already holds, found in the facts and turned into the shape a 'Problem' takes
-- around them. What a registration and a waitlist each mean is in "Commitment"; this module is that
-- meaning for the minimum-quarter model, and "Plan.Compile" is its only caller.
--
-- A commitment changes the problem, never the solver's freedom to ignore it:
--
--  * a registered section of a course not yet held is the course's only offering, in its own term, and
--    the course carries no prerequisite, corequisite or enrollment bar of its own: the registration stands
--    as stated, and what the record does not show as met is a 'CommitmentNote';
--  * every stated section takes its meeting times out of the term for the sections of other courses;
--  * a waitlisted course is not offered in its term at all, and counts toward nothing;
--  * a term's cap makes room for what is registered in it, and says so when that exceeds the stated cap.
module Plan.Commitments
  ( HoldError (..)
  , Holds
  , resolveHolds
  , pinnedSet
  , aroundHolds
  , capWithHolds
  , committedSections
  , holdAssumptions
  , renderHoldError
  ) where

import Data.List (nub)
import qualified Data.List.NonEmpty as NE
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Set (Set)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Plan.Facts
import Plan.IR
import Plan.Scenario

data HoldError
  = HoldTermNotExact TermId Crn        -- ^ the term is outside the horizon, or has no published schedule to find a section in
  | HoldCrnUnknown TermId Crn          -- ^ no section of the term's schedule carries this CRN
  | HoldStatedTwice TermId Crn
  | HoldRegisteredTwice CourseId [Crn] -- ^ two or more registered sections of one course, in any terms
  deriving (Eq, Show)

-- | The stated holds, each with the section it names, against the courses the scenario already holds.
data Holds = Holds
  { hoSections :: [(SectionHold, SectionFact)]
  , hoHeld :: Set CourseId
  , hoTermOrder :: Map TermId Int
  }

resolveHolds :: CatalogFacts -> Scenario -> Either HoldError Holds
resolveHolds facts scen = do
  found <- traverse one stated
  case [h | (h : _ : _) <- sameSection] of
    h : _ -> Left (HoldStatedTwice (holdTerm h) (holdCrn h))
    [] -> Right ()
  let registered = [(secCourse s, secCrn s) | (h, s) <- found, holdStanding h == Registered]
  case [(c, crns) | c <- nub (map fst registered), let crns = [crn | (c', crn) <- registered, c' == c], length crns > 1] of
    (c, crns) : _ -> Left (HoldRegisteredTwice c crns)
    [] -> Right ()
  Right (Holds found (M.keysSet (scenHeldCourses scen)) order)
  where
    stated = scenCommitments scen
    -- one section stated twice, under one standing or both
    sameSection = [[h | h <- stated, holdTerm h == t, holdCrn h == crn] | (t, crn) <- nub [(holdTerm h, holdCrn h) | h <- stated]]
    order = M.fromList (zip (map fst (scenHorizon scen)) [0 ..])
    exact = M.fromList [(t, secs) | ExactTermSchedule t secs _ <- cfOfferings facts]
    one h
      | not (holdTerm h `M.member` order) = Left (HoldTermNotExact (holdTerm h) (holdCrn h))
      | otherwise = case M.lookup (holdTerm h) exact of
          Nothing -> Left (HoldTermNotExact (holdTerm h) (holdCrn h))
          Just secs -> case [s | ss <- M.elems secs, s <- ss, secCrn s == holdCrn h] of
            s : _ -> Right (h, s)
            [] -> Left (HoldCrnUnknown (holdTerm h) (holdCrn h))

-- | Registered sections of courses not already held: the course is taken there, in that section.
pinned :: Holds -> Map CourseId (TermId, SectionFact)
pinned ho = M.fromList
  [ (secCourse s, (holdTerm h, s))
  | (h, s) <- hoSections ho, holdStanding h == Registered, not (secCourse s `S.member` hoHeld ho) ]

pinnedSet :: Holds -> Set CourseId
pinnedSet = M.keysSet . pinned

-- | One exact term's sections once the holds are in it, and the conflicting pairs left to enforce. @open@
-- is what the scenario's own policies admit. Pinned courses keep only their registered section, here and
-- nowhere else; waitlisted courses leave the term; a section that collides with a stated one goes. Two
-- stated sections that collide are both kept: that is a note for the reader, not an infeasible model.
aroundHolds :: Holds -> TermId -> Map CourseId [SectionFact] -> (Map CourseId [SectionFact], Set (Crn, Crn))
aroundHolds ho t open = (kept, conflictPairs kept `S.difference` conflictPairs mine)
  where
    here = [(h, s) | (h, s) <- hoSections ho, holdTerm h == t]
    busy = map snd here
    mine = M.fromList [(c, [s]) | (c, (t', s)) <- M.toList (pinned ho), t' == t]
    waitlisted = S.fromList [secCourse s | (h, s) <- here, holdStanding h == Waitlisted]
    clear s = not (any (sectionsConflict s) busy)
    others = M.filter (not . null) (M.map (filter clear) (open `M.withoutKeys` (pinnedSet ho `S.union` waitlisted)))
    kept = M.union mine others

-- | A term's cap with the holds in it, and the assumption that says so when they exceed the stated cap. A
-- registration for a course already held reserves its catalog units; the pinned courses' own units are
-- counted by the model, so the cap is only kept from falling below them.
capWithHolds :: Holds -> CatalogFacts -> TermId -> HalfUnits -> (HalfUnits, [Provenance])
capWithHolds ho facts t stated =
  ( max (stated - reserved) load
  , [ FromScenario "registered-load"
        (unTerm t <> ": the registered sections carry " <> renderHalf (reserved + load) <> " units, over the unit cap of "
           <> renderHalf stated <> "; they are kept, and nothing is added to the term")
    | reserved + load > stated ] )
  where
    unitsOf c = maybe 0 curAttempted (M.lookup c (cfUnits facts))
    reserved = sum [ unitsOf (secCourse s) | (h, s) <- hoSections ho, holdTerm h == t
                   , holdStanding h == Registered, secCourse s `S.member` hoHeld ho ]
    load = sum [unitsOf c | (c, (t', _)) <- M.toList (pinned ho), t' == t]

-- | The holds as the problem reports them, each with its notes. A prerequisite is read against what is held
-- and what is registered in an earlier term, after the scenario's clearances: nothing the plan itself adds
-- can precede a registration that is already made.
committedSections :: Holds -> CatalogFacts -> Map ClearanceKey Provenance -> [CommittedSection]
committedSections ho facts cleared =
  [ CommittedSection (holdTerm h) (secCrn s) c (holdStanding h) (curAttempted <$> M.lookup c (cfUnits facts)) (c `M.member` pinned ho && holdStanding h == Registered) (notes h s)
  | (h, s) <- hoSections ho, let c = secCourse s ]
  where
    termOf h = M.findWithDefault 0 (holdTerm h) (hoTermOrder ho)
    before h = hoHeld ho `S.union` S.fromList
      [c | (c, (t', _)) <- M.toList (pinned ho), M.findWithDefault 0 t' (hoTermOrder ho) < termOf h]
    notes h s =
      [AlreadyHeld | secCourse s `S.member` hoHeld ho]
        ++ [ PrerequisiteNotShown why
           | not (secCourse s `S.member` hoHeld ho)
           , clause <- M.findWithDefault [] (secCourse s) (cfPrereqs facts)
           , Just why <- [unmet (before h) clause] ]
        ++ [ OverlapsCommitted (secCrn o)
           | (h', o) <- hoSections ho, holdTerm h' == holdTerm h, secCrn o /= secCrn s, sectionsConflict s o ]
        ++ [MeetingTimeUnresolved | not (null (ssUnresolved (secSchedule s)))]
    unmet have clause = case clause of
      AnyCourseOf alts
        | any (`S.member` have) alts -> Nothing
        | otherwise -> Just ("none of " <> T.intercalate ", " (map unCourse (NE.toList alts)) <> " is held or registered in an earlier term")
      RequiresClearance key wording alts
        | key `M.member` cleared -> Nothing
        | maybe False (any (`S.member` have)) alts -> Nothing
        | otherwise -> Just (wording <> " (not stated as met; clearance key " <> unKey key <> ")")

-- | One assumption line per hold: a result that kept a registration says the request stated it.
holdAssumptions :: Holds -> [Provenance]
holdAssumptions ho =
  [ FromScenario rule (unTerm (holdTerm h) <> " CRN " <> unCrn (secCrn s) <> " (" <> unCourse (secCourse s) <> "): " <> meaning)
  | (h, s) <- hoSections ho
  , let (rule, meaning) = case (holdStanding h, secCourse s `S.member` hoHeld ho) of
          (Registered, False) -> ("registered", "stated in the planning request; every plan takes the course in this section")
          (Registered, True) -> ("registered", "stated in the planning request; the course is already held, so the section only reserves its time and units")
          (Waitlisted, _) -> ("waitlisted", "stated in the planning request; counted toward nothing, its meeting times kept free and the course not planned in this term")
  ]

renderHoldError :: HoldError -> Text
renderHoldError err = case err of
  HoldTermNotExact t crn ->
    "CRN " <> unCrn crn <> " was stated for " <> unTerm t <> ", which is not a quarter of this plan with a published schedule; a commitment can only be found in one"
  HoldCrnUnknown t crn -> "CRN " <> unCrn crn <> " is not in the " <> unTerm t <> " schedule snapshot"
  HoldStatedTwice t crn -> "CRN " <> unCrn crn <> " is stated more than once for " <> unTerm t
  HoldRegisteredTwice c crns ->
    unCourse c <> " is stated as registered in " <> T.pack (show (length crns)) <> " sections (CRN "
      <> T.intercalate ", CRN " (map unCrn crns) <> "); a course is taken once"

renderHalf :: HalfUnits -> Text
renderHalf (HalfUnits n)
  | even n = T.pack (show (n `div` 2))
  | otherwise = T.pack (show (n `div` 2)) <> ".5"

unCourse :: CourseId -> Text
unCourse (CourseId t) = t

unTerm :: TermId -> Text
unTerm (TermId t) = t

unCrn :: Crn -> Text
unCrn (Crn t) = t

unKey :: ClearanceKey -> Text
unKey (ClearanceKey t) = t
