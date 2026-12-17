{-# LANGUAGE OverloadedStrings #-}
-- | What must be true of a plan, whichever student and whichever programme it is for.
--
-- Every fixture under @test\/fixtures\/students@ and every programme under @..\/data\/programs@ is
-- discovered at run time: a fixture is any directory holding a @fixture.json@, a programme is any
-- @.json@ file in the programmes directory. Adding either needs no change here. Nothing in this
-- module is a major's name -- the slugs, titles and expected figures all come out of the data.
--
-- The invariants are the ones that hold for any correct plan:
--
--  * a pick is a real offering of that term, in a section that is open and the offering's own;
--  * a prerequisite is held before the term that needs it, never beside it or after it;
--  * the per-term unit totals are the picks' own units and never exceed the cap the record states,
--    and the cap and the earned units are the ones the fixture declares;
--  * two classes in one term never collide, and a section whose time is online-asynchronous or TBA
--    is handled as its own case and said out loud in the plan rather than assumed away;
--  * a slot is filled only by a course on its own list, never more often than its count says, and a
--    slot no offered course can fill is reported open.
module InvariantSpec (invariantTests) where

import Control.Monad (filterM)
import Data.Aeson (FromJSON (..), eitherDecodeFileStrict, withObject, (.!=), (.:), (.:?))
import Data.Char (isDigit)
import Data.List (group, intercalate, isInfixOf, nub, sort)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath (takeFileName)
import System.IO.Unsafe (unsafePerformIO)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (Assertion, assertBool, testCase)

import PlanReport (World (..), horizonTermsFor, loadWorld, programSlots, renderPlan, scenario, termNamed)
import Planner
import Prereq (PrereqStatus (..), codesIn, prereqStatus)
import Programs (ProgramRef (..), Readable (..), catalogPrograms, programsDir, readablePrograms)
import Report (Summary (..), summary)
import Requirements (Prefs (..), Slot (..), loadSlots)
import Schedule
import TestPaths (testData)

-- ---------------------------------------------------------------------------------------------
-- the files

-- | The manifest a fixture directory carries.
data Manifest = Manifest
  { mfName :: String
  , mfProgram :: String
  , mfHorizon :: [String]
  }

instance FromJSON Manifest where
  parseJSON = withObject "fixture" $ \o ->
    Manifest <$> o .: "fixture" <*> o .: "program" <*> o .:? "horizon" .!= []

-- | A @{before, after}@ edge the fixture's own generator checked against the schedule's
-- prerequisite text, so the edge is Foothill's claim rather than the fixture's.
data Edge = Edge { edBefore :: String, edAfter :: String } deriving (Eq, Show)

instance FromJSON Edge where
  parseJSON = withObject "edge" $ \o -> Edge <$> o .: "before" <*> o .: "after"

data Units = Units
  { unCap :: Double
  , unDegree :: Double
  , unEarned :: Double
  , unRemaining :: Double
  }

instance FromJSON Units where
  parseJSON = withObject "units" $ \o ->
    Units <$> o .: "cap_per_term" <*> o .: "degree_units" <*> o .: "earned" <*> o .: "remaining"

-- | What the fixture says any correct plan must satisfy.
data Expected = Expected
  { exUnits :: Units
  , exEdges :: [Edge]
  , exMustAppear :: M.Map String String
  , exUnfillable :: [String]
  }

instance FromJSON Expected where
  parseJSON = withObject "expected-plan" $ \o ->
    Expected
      <$> o .: "units"
      <*> o .:? "prerequisite_order_required" .!= []
      <*> o .:? "courses_that_must_appear" .!= M.empty
      <*> o .:? "slots_unfillable_in_horizon" .!= []

-- | A programme file's own declared and parsed unit totals.
data ProgramUnits = ProgramUnits
  { puDeclared :: Maybe String
  , puParsed :: Maybe Double
  , puCheck :: Maybe String
  }

instance FromJSON ProgramUnits where
  parseJSON = withObject "program" $ \o ->
    ProgramUnits <$> o .:? "declared_units" <*> o .:? "parsed_units" <*> o .:? "unit_check"

decodeFile :: FromJSON a => FilePath -> IO a
decodeFile f = eitherDecodeFileStrict f >>= either (\e -> fail (f ++ ": " ++ e)) pure

-- ---------------------------------------------------------------------------------------------
-- discovery

studentsDir :: FilePath
studentsDir = "test/fixtures/students"

-- | A fixture is any directory under 'studentsDir' holding a @fixture.json@.
fixtureDirs :: [FilePath]
fixtureDirs = unsafePerformIO $ do
  there <- doesDirectoryExist studentsDir
  if not there
    then pure []
    else do
      names <- sort <$> listDirectory studentsDir
      let path n = studentsDir ++ "/" ++ n
      map path <$> filterM (\n -> doesFileExist (path n ++ "/fixture.json")) names
{-# NOINLINE fixtureDirs #-}

-- | Every programme the data directory has requirements for. The catalog lists more than this --
-- a programme whose page the parser cannot yet read is listed with a reason and no requirements --
-- and those are checked by 'flaggedTests' instead, because there is nothing to plan from.
catalogSlugs :: [String]
catalogSlugs = unsafePerformIO (map prSlug <$> readablePrograms testData)
{-# NOINLINE catalogSlugs #-}

-- | Every programme the catalog lists that this repository cannot yet read, and why.
flagged :: [(String, String)]
flagged = unsafePerformIO $ do
  ps <- catalogPrograms testData
  pure [(prSlug p, r) | p <- ps, Unreadable r <- [prState p]]
{-# NOINLINE flagged #-}

manifestOf :: FilePath -> Manifest
manifestOf d = unsafePerformIO (decodeFile (d ++ "/fixture.json"))

-- | Every (student, programme) pair to plan: each fixture against the programme it declares, and --
-- so that a programme with no fixture of its own is planned too -- every catalog programme against
-- the first fixture.
casePairs :: [(FilePath, String)]
casePairs = nub (own ++ crossed)
  where
    own = [(d, mfProgram (manifestOf d)) | d <- fixtureDirs]
    crossed = case fixtureDirs of
      d : _ -> [(d, s) | s <- catalogSlugs]
      [] -> []

-- ---------------------------------------------------------------------------------------------
-- one planned case

data Case = Case
  { caLabel :: String
  , caProgram :: String
  , caWorld :: World
  , caConfig :: Config
  , caPlan :: Plan
  , caExpectedFor :: Maybe Expected   -- ^ only where the fixture's own programme was planned
  }

loadCase :: FilePath -> String -> IO Case
loadCase dir prog = do
  mf <- pure (manifestOf dir)
  ex <- if mfProgram mf == prog then Just <$> decodeFile (dir ++ "/expected-plan.json") else pure Nothing
  horizon <- horizonTermsFor (max 2 (length (mfHorizon mf))) testData
  w <- loadWorld (dir ++ "/foothill.pesc.xml") (dir ++ "/ucsc.pesc.xml") horizon
  majorSlots <- programSlots w testData prog
  let (cfg, _) = scenario w majorSlots False
  pure Case
    { caLabel = takeFileName dir ++ " planned for " ++ prog
    , caProgram = prog
    , caWorld = w
    , caConfig = cfg
    , caPlan = planRolling 2 cfg
    , caExpectedFor = ex
    }

-- ---------------------------------------------------------------------------------------------
-- helpers

problems :: [String] -> Assertion
problems ps = assertBool ("\n" ++ intercalate "\n" ps ++ "\n") (null ps)

near :: Double -> Double -> Bool
near a b = abs (a - b) < 1e-6

units :: Offering -> Double
units = fromRational . ofUnits

terms :: Case -> Int
terms = length . cfgOfferings . caConfig

picksIn :: Case -> Int -> [Pick]
picksIn ca t = [k | k <- plPicks (caPlan ca), pkTerm k == t]

plannedIds :: Case -> [String]
plannedIds = map (ofId . pkOffer) . plPicks . caPlan

termOf :: Case -> String -> Maybe Int
termOf ca code = case [pkTerm k | k <- plPicks (caPlan ca), ofId (pkOffer k) == code] of
  t : _ -> Just t
  [] -> Nothing

heldThrough :: Case -> Int -> S.Set String
heldThrough ca t = S.union (cfgHeld (caConfig ca))
  (S.fromList [ofId (pkOffer k) | k <- plPicks (caPlan ca), pkTerm k <= t])

heldBefore :: Case -> Int -> S.Set String
heldBefore ca t = S.union (cfgHeld (caConfig ca))
  (S.fromList [ofId (pkOffer k) | k <- plPicks (caPlan ca), pkTerm k < t])

subjectOf :: String -> String
subjectOf = unwords . init . words

-- | The trailing figure of @\"Major 73\"@.
trailingNumber :: String -> Maybe Double
trailingNumber s = case reverse (words s) of
  w : _ | not (null w), all (\c -> isDigit c || c == '.') w -> Just (read w)
  _ -> Nothing

-- | A subject and a number, the shape every ingester writes. The subject may itself be two words
-- (@\"C S 1A\"@ is one course), so only the split into \"something, then a number\" is checked.
looksLikeCourseCode :: String -> Bool
looksLikeCourseCode c = case reverse (words c) of
  num : rest@(_ : _) -> any isDigit num && all (not . null) rest
  _ -> False

-- | Do these two sections' published meetings fall on the same day at the same time, in terms that
-- overlap? Worked out here from the raw days, clock times and dates rather than through
-- "Schedule"'s own comparison, so that a bug in that comparison is something these tests can see.
clashesRaw :: Section -> Section -> Bool
clashesRaw a b = datesOverlap && or [meet x y | x <- secMeetings a, y <- secMeetings b]
  where
    (s1, e1) = secDates a
    (s2, e2) = secDates b
    datesOverlap = s1 <= e2 && s2 <= e1
    meet x y = case (mTime x, mTime y) of
      (Just (x1, x2), Just (y1, y2)) ->
        any (`elem` meetingDays y) (meetingDays x) && x1 < y2 && y1 < x2
      _ -> False

-- ---------------------------------------------------------------------------------------------
-- the invariants

-- | The planner planned something. Without this every other invariant could hold vacuously.
planIsNotEmpty :: Case -> Assertion
planIsNotEmpty ca = problems $
  [ "nothing was planned, though " ++ show (length (cfgSlots cfg)) ++ " slot(s) are open and "
      ++ show (length fillable) ++ " of them have an offered course"
  | null (plPicks (caPlan ca)), not (null fillable) ]
  ++ [ "nothing was filled, though " ++ show (length (plPicks (caPlan ca))) ++ " course(s) were planned"
     | null (plFills (caPlan ca)), not (null (plPicks (caPlan ca))) ]
  where
    cfg = caConfig ca
    offered = S.fromList [ofId o | ts <- cfgOfferings cfg, o <- ts]
    fillable = [s | s <- cfgSlots cfg, any (`S.member` offered) (slCodes s)]

-- | Every pick is a real, open section of a course that term actually offers, and no course is
-- planned twice or planned at all when it is already held.
wellFormed :: Case -> Assertion
wellFormed ca = problems (concatMap one (plPicks (caPlan ca)) ++ repeats)
  where
    cfg = caConfig ca
    n = terms ca
    one k =
      let t = pkTerm k
          o = pkOffer k
          sec = pkSection k
          at = ofId o ++ " in term " ++ show t
      in if t < 0 || t >= n
           then [at ++ ": term out of range (" ++ show n ++ " terms planned)"]
           else
             [at ++ ": that term does not offer it" | o `notElem` (cfgOfferings cfg !! t)]
               ++ [at ++ ": section " ++ secName sec ++ " is not one of the offering's" | sec `notElem` ofSections o]
               ++ [at ++ ": section " ++ secName sec ++ " is " ++ secStatus sec | secStatus sec == "Closed"]
               ++ [at ++ ": already held, so it must not be planned" | ofId o `S.member` cfgHeld cfg]
    repeats =
      [ "planned twice: " ++ c
      | c : _ : _ <- group (sort (plannedIds ca)) ]

-- | A prerequisite is satisfied by what is held plus what strictly earlier terms complete -- never
-- by the same term, never by a later one. A corequisite is satisfied by the end of its own term.
prerequisitesInOrder :: Case -> Assertion
prerequisitesInOrder ca = problems (concatMap one (plPicks (caPlan ca)))
  where
    one k =
      let t = pkTerm k
          o = pkOffer k
          at = ofId o ++ " in term " ++ show t
          before = heldBefore ca t
          needed = codesIn (ofPrereq o)
          sameOrLater = [c | c <- needed, maybe False (>= t) (termOf ca c)]
          coNeed = codesIn (ofCoreq o)
      in case prereqStatus before (ofPrereq o) of
           PrUnmet missing ->
             [at ++ ": prerequisite " ++ show (ofPrereq o) ++ " is unmet; needs " ++ unwords missing]
           PrCheck note ->
             [ at ++ ": prerequisite cannot be decided (" ++ note ++ ") and the plan supplies "
                 ++ unwords sameOrLater ++ " no earlier than this term"
             | not (null sameOrLater) ]
           PrOK -> []
         ++ [ at ++ ": corequisite " ++ show (ofCoreq o) ++ " is neither held nor taken by the end of the term"
            | not (null coNeed), not (any (`S.member` heldThrough ca t) coNeed) ]

-- | The @{before, after}@ edges the fixture declares, in the weak form that survives a plan picking
-- an honours variant instead: where the plan contains both ends, the earlier one is earlier.
declaredOrder :: Case -> Assertion
declaredOrder ca = problems $ case caExpectedFor ca of
  Nothing -> []
  Just ex ->
    [ edBefore e ++ " (term " ++ show tb ++ ") must come before " ++ edAfter e ++ " (term " ++ show ta ++ ")"
    | e <- exEdges ex
    , Just tb <- [termOf ca (edBefore e)]
    , Just ta <- [termOf ca (edAfter e)]
    , tb >= ta ]

-- | Per-term unit totals are the picks' own units, stay inside the cap, and the cap and the earned
-- units are the ones the fixture declares.
unitTotals :: Case -> Assertion
unitTotals ca = problems (shape ++ perTerm ++ declared)
  where
    p = caPlan ca
    n = terms ca
    cap = pMaxUnits (wPrefs (caWorld ca))
    shape =
      [ "plUnits has " ++ show (length (plUnits p)) ++ " entries for " ++ show n ++ " terms"
      | length (plUnits p) /= n ]
    perTerm
      | length (plUnits p) /= n = []
      | otherwise = concat
          [ [ "term " ++ show t ++ ": plan says " ++ show got ++ " units, the picks come to " ++ show want
            | not (near got want) ]
            ++ [ "term " ++ show t ++ ": " ++ show got ++ " units is over the cap of " ++ show cap
               | got > cap + 1e-9 ]
          | t <- [0 .. n - 1]
          , let got = plUnits p !! t
          , let want = sum (map (units . pkOffer) (picksIn ca t)) ]
    declared = case caExpectedFor ca of
      Nothing -> []
      Just ex ->
        let u = exUnits ex
            earned = fromRational (sEarned (summary (wFoothill (caWorld ca))))
        in [ "the record states a cap of " ++ show cap ++ ", the fixture declares " ++ show (unCap u)
           | not (near cap (unCap u)) ]
           ++ [ "the transcript earns " ++ show earned ++ " units, the fixture declares " ++ show (unEarned u)
              | not (near earned (unEarned u)) ]
           ++ [ "declared units do not add up: " ++ show (unEarned u) ++ " earned + " ++ show (unRemaining u)
                  ++ " remaining /= " ++ show (unDegree u)
              | not (near (unEarned u + unRemaining u) (unDegree u)) ]

-- | No two classes in a term collide. A section with no meeting time at all (online asynchronous)
-- cannot collide and is reported as such; a section whose time the snapshot prints as TBA is
-- reported as unverifiable rather than assumed free; only those two kinds leave an overlap Unknown.
noTimeConflicts :: Case -> Assertion
noTimeConflicts ca = problems (concatMap perTerm [0 .. terms ca - 1] ++ concatMap noted (plPicks (caPlan ca)))
  where
    rendered = renderPlan (pMaxUnits (wPrefs (caWorld ca))) (map termNamed (wTermNames (caWorld ca))) (caPlan ca)
    perTerm t = concat
      [ [ "term " ++ show t ++ ": " ++ label a ++ " and " ++ label b ++ " collide"
        | clashesRaw (pkSection a) (pkSection b) ]
        ++ [ "term " ++ show t ++ ": " ++ label a ++ " and " ++ label b
               ++ " collide by the schedule's own reckoning"
           | sectionsConflict (pkSection a) (pkSection b) || sectionOverlap (pkSection a) (pkSection b) == Clash ]
        ++ [ "term " ++ show t ++ ": " ++ label a ++ " and " ++ label b
               ++ ": sectionsConflict says " ++ show (sectionsConflict (pkSection a) (pkSection b))
               ++ " but the meeting times say " ++ show (clashesRaw (pkSection a) (pkSection b))
           | sectionsConflict (pkSection a) (pkSection b) /= clashesRaw (pkSection a) (pkSection b) ]
        ++ [ "term " ++ show t ++ ": " ++ label a ++ " and " ++ label b
               ++ " are Unknown, but both publish their times"
           | sectionOverlap (pkSection a) (pkSection b) == Unknown
           , sectionTime (pkSection a) /= TimeUnknown, sectionTime (pkSection b) /= TimeUnknown ]
      | (i, a) <- zip [0 :: Int ..] (picksIn ca t)
      , (j, b) <- zip [0 :: Int ..] (picksIn ca t)
      , i < j ]
    label k = ofId (pkOffer k) ++ "/" ++ secName (pkSection k)
    noted k =
      let sec = pkSection k
          note = timeNote sec
          at = ofId (pkOffer k) ++ "/" ++ secName sec
      in case sectionTime sec of
           Timed -> ["published times must carry no note, but " ++ at ++ " says " ++ show note | not (null note)]
           Asynchronous ->
             ["no-meeting-time section " ++ at ++ " carries no note" | null note]
               ++ ["the plan does not report " ++ at ++ " as having no meeting time" | not (note `isInfixOf` rendered)]
           TimeUnknown ->
             ["TBA section " ++ at ++ " carries no note" | null note]
               ++ ["the TBA note for " ++ at ++ " does not say the conflict could not be checked"
                  | not ("NOT be checked" `isInfixOf` note)]
               ++ ["the plan does not report " ++ at ++ " as TBA" | not (note `isInfixOf` rendered)]

-- | A slot is filled only by a course on its own list and by a course the plan actually takes (or
-- the student already holds); never more often than its count; distinct-subject slots get distinct
-- subjects; and every slot instance is either filled or reported open, exactly once.
fillsAreLegal :: Case -> Assertion
fillsAreLegal ca = problems (concatMap one (plFills p) ++ counts ++ distinct ++ partition')
  where
    p = caPlan ca
    cfg = caConfig ca
    have = S.union (cfgHeld cfg) (S.fromList (plannedIds ca))
    one f =
      let s = siSlot (fiSlot f)
          c = fiCourse f
      in ["slot " ++ slId s ++ " filled by " ++ c ++ ", which is not on its list" | c `notElem` slCodes s]
           ++ ["slot " ++ slId s ++ " filled by " ++ c ++ ", which is neither held nor planned" | not (c `S.member` have)]
    byId = M.fromListWith (++) [(slId (siSlot (fiSlot f)), [fiCourse f]) | f <- plFills p]
    counts =
      [ "slot " ++ slId s ++ " allows " ++ show (slCount s) ++ " fill(s) but has " ++ show (length cs)
      | s <- cfgSlots cfg, Just cs <- [M.lookup (slId s) byId], length cs > slCount s ]
    distinct =
      [ "slot " ++ slId s ++ " needs distinct subjects but was filled by " ++ unwords cs
      | s <- cfgSlots cfg, slDistinct s, Just cs <- [M.lookup (slId s) byId]
      , length (nub (map subjectOf cs)) /= length cs ]
    partition' =
      [ "the plan accounts for " ++ show (length (plFills p) + length (plUnfilled p))
          ++ " slot instances; there are " ++ show (length allInsts)
      | length (plFills p) + length (plUnfilled p) /= length allInsts ]
    allInsts = expand (cfgPrefs cfg) (cfgSlots cfg)

-- | What the fixture says about slots: one no offered course can fill must be reported open, and a
-- single-option slot, if it is filled at all, is filled by that option.
slotsAsDeclared :: Case -> Assertion
slotsAsDeclared ca = problems $ case caExpectedFor ca of
  Nothing -> []
  Just ex ->
    [ "slot " ++ i ++ " cannot be filled inside the horizon but is not reported open"
    | i <- exUnfillable ex
    , i `notElem` [slId (siSlot si) | si <- plUnfilled (caPlan ca)] ]
    ++
    [ "slot " ++ i ++ " has one offered option (" ++ c ++ ") but was filled by " ++ f
    | (i, c) <- M.toList (exMustAppear ex)
    , f <- [fiCourse x | x <- plFills (caPlan ca), slId (siSlot (fiSlot x)) == i]
    , f /= c ]
    ++
    [ "slot " ++ i ++ " is neither filled with " ++ c ++ " nor reported open"
    | (i, c) <- M.toList (exMustAppear ex)
    , i `elem` map slId (cfgSlots (caConfig ca))
    , null [() | x <- plFills (caPlan ca), slId (siSlot (fiSlot x)) == i]
    , i `notElem` [slId (siSlot si) | si <- plUnfilled (caPlan ca)] ]

-- ---------------------------------------------------------------------------------------------
-- the programme files themselves

programFileTests :: String -> TestTree
programFileTests slug = testGroup slug
  [ testCase "its slots are major slots with a code to fill them" $ do
      slots <- loadSlots (programsDir testData ++ "/" ++ slug ++ ".json")
      problems $ concat
        [ ["slot " ++ show (slId s) ++ " has no id" | null (slId s)]
            ++ ["slot " ++ slId s ++ " is in group " ++ show (slGroup s) ++ ", not " ++ show majorGroup
               | slGroup s /= majorGroup]
            ++ ["slot " ++ slId s ++ " needs " ++ show (slCount s) ++ " course(s)" | slCount s < 1]
            ++ ["slot " ++ slId s ++ " lists no codes" | null (slCodes s)]
            ++ ["slot " ++ slId s ++ " lists a malformed code: " ++ unwords bad | not (null bad)]
        | s <- slots
        , let bad = filter (not . looksLikeCourseCode) (slCodes s) ]
  , testCase "its parsed units match the units it declares" $ do
      pu <- decodeFile (programsDir testData ++ "/" ++ slug ++ ".json") :: IO ProgramUnits
      problems $
        [ "parsed_units " ++ show parsed ++ " /= the figure in declared_units " ++ show d
        | Just d <- [puDeclared pu], Just parsed <- [puParsed pu]
        , Just want <- [trailingNumber d], not (near parsed want) ]
        ++ [ "unit_check reports a mismatch: " ++ c
           | Just c <- [puCheck pu], "MISMATCH" `isInfixOf` c ]
  ]

-- ---------------------------------------------------------------------------------------------

caseTests :: FilePath -> String -> TestTree
caseTests dir prog =
  withResource (loadCase dir prog) (const (pure ())) $ \get ->
    testGroup (takeFileName dir ++ " / " ++ prog)
      [ testCase "the planner planned something, so nothing below is vacuous" (get >>= planIsNotEmpty)
      , testCase "every pick is an open section of a course that term offers" (get >>= wellFormed)
      , testCase "every prerequisite is held before the term that needs it" (get >>= prerequisitesInOrder)
      , testCase "the order the fixture declares is the order planned" (get >>= declaredOrder)
      , testCase "unit totals are the picks' own and stay inside the declared cap" (get >>= unitTotals)
      , testCase "no two classes in a term collide; TBA and online are explicit" (get >>= noTimeConflicts)
      , testCase "every fill is legal and every slot is accounted for" (get >>= fillsAreLegal)
      , testCase "unfillable and single-option slots behave as declared" (get >>= slotsAsDeclared)
      ]

invariantTests :: TestTree
invariantTests = testGroup "program-agnostic invariants"
  [ testCase "there are fixtures and programmes to check" $
      problems $
        ["no fixture directory under " ++ studentsDir ++ " holds a fixture.json" | null fixtureDirs]
          ++ ["no programme files under " ++ programsDir testData | null catalogSlugs]
  , testCase "a programme the parser cannot read is listed with a reason, never silently dropped" $
      problems
        [ slug ++ " is flagged unreadable but records no reason"
        | (slug, reason) <- flagged, null (words reason) ]
  , testGroup "every programme file" (map programFileTests catalogSlugs)
  , testGroup "every student, planned" [caseTests d s | (d, s) <- casePairs]
  , testCase "every fixture's own programme is one the data directory records" $
      problems
        [ mfName (manifestOf d) ++ " declares the programme " ++ show (mfProgram (manifestOf d))
            ++ ", which is not in " ++ programsDir testData
        | d <- fixtureDirs, mfProgram (manifestOf d) `notElem` catalogSlugs ]
  ]
