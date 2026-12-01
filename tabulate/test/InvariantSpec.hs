{-# LANGUAGE OverloadedStrings #-}
-- | What must be true of a plan, whichever student and whichever programme it is for.
--
-- Every fixture under @test\/fixtures\/students@ and every programme under @..\/data\/programs@ is
-- discovered at run time: a fixture is any directory holding a @fixture.json@, a programme is any
-- @.json@ file in the programmes directory. Adding either needs no change here. Nothing in this
-- module is a major's name -- the slugs, titles and expected figures all come out of the data.
--
-- 'registeredFixtures' is the one list this module does keep: discovery alone cannot tell a
-- fixture that was never written from one that was deleted, so the roll is called explicitly and
-- checked against what is on disk.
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
--
-- And, of the audit text each fixture carries, the quirks that make it worth having: see
-- 'webAuditTests' and 'parserBaselineTests'.
module InvariantSpec (invariantTests) where

import Control.Monad (filterM)
import Data.Aeson (FromJSON (..), eitherDecodeFileStrict, withObject, (.!=), (.:), (.:?))
import Data.Char (isDigit, isSpace, isUpper)
import Data.List (group, intercalate, isInfixOf, isPrefixOf, nub, sort, tails)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath (takeFileName)
import System.IO.Unsafe (unsafePerformIO)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (Assertion, assertBool, testCase)

import Ingest.Audit (Row (..), SlotRule, loadSlotRules, parseRows, requirementSlots, slotRulesPath)
import PlanReport (World (..), horizonTermsFor, loadWorld, programSlots, renderPlan, scenario)
import Planner
import Prereq (PrereqStatus (..), codesIn, prereqStatus)
import Programs (ProgramRef (..), catalogPrograms, programsDir)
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
  , mfShape :: String                 -- ^ which shape @audit-web.txt@ is written in
  , mfPaste :: Maybe WebPaste         -- ^ present exactly when that shape is @\"paste\"@
  }

instance FromJSON Manifest where
  parseJSON = withObject "fixture" $ \o ->
    Manifest
      <$> o .: "fixture"
      <*> o .: "program"
      <*> o .:? "horizon" .!= []
      <*> o .:? "web_audit_shape" .!= "cells"
      <*> o .:? "web_paste"

-- | One course record as a web paste prints it: five fields, each on its own line.
data PasteRecord = PasteRecord
  { prCode :: String
  , prTitle :: String
  , prGrade :: String
  , prUnits :: String
  , prTerm :: String
  }
  deriving (Eq, Show)

instance FromJSON PasteRecord where
  parseJSON = withObject "course record" $ \o ->
    PasteRecord <$> o .: "code" <*> o .: "title" <*> o .: "grade" <*> o .: "units" <*> o .: "term"

-- | What a fixture says is in its web paste, and whether the parser can read it yet.
--
-- The generator derives every figure here from the paste it just wrote, so the two cannot drift.
-- @parser_reads_it@ is the handoff to the parser work: while it is false this module asserts that
-- @Ingest.Audit@ really does refuse the file -- that is what makes these fixtures a failing test
-- of today's parser rather than a claim about it. The change that teaches
-- @tabulate\/src\/Ingest\/Audit.hs@ the paste shape sets it true, and the same tests then hold the
-- parser to the records and lists below.
data WebPaste = WebPaste
  { wpParsed :: Bool
  , wpLines :: Int
  , wpTruncated :: Bool
  , wpTrailingNewline :: Bool
  , wpBlocks :: Int
  , wpRepeats :: Int
  , wpTabHeaders :: Int
  , wpRecords :: [PasteRecord]
  , wpCutShort :: Int
  , wpStillNeeded :: [String]
  , wpCrossRefs :: [String]
  }

instance FromJSON WebPaste where
  parseJSON = withObject "web paste" $ \o ->
    WebPaste
      <$> o .: "parser_reads_it"
      <*> o .: "lines"
      <*> o .: "truncated"
      <*> o .: "trailing_newline"
      <*> o .: "requirement_blocks"
      <*> o .: "heading_repeats"
      <*> o .: "tab_headers"
      <*> o .: "course_records"
      <*> o .: "records_cut_short"
      <*> o .: "still_needed_lists"
      <*> o .: "cross_references"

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

-- | Every programme the data directory records, by slug.
catalogSlugs :: [String]
catalogSlugs = unsafePerformIO (map prSlug <$> catalogPrograms testData)
{-# NOINLINE catalogSlugs #-}

manifestOf :: FilePath -> Manifest
manifestOf d = unsafePerformIO (decodeFile (d ++ "/fixture.json"))

-- | Every fixture this suite expects to find, and the shape its @audit-web.txt@ is written in.
--
-- Discovery is automatic, so planning a new fixture needs no change here; this roll is the other
-- half of that bargain. It fails when a fixture disappears, which discovery cannot notice, and it
-- fails when one arrives unregistered, which is how a fixture gets written without anyone deciding
-- what its audit text is supposed to prove.
--
--  * @cells@ -- the tidy one-cell-per-line export: the page's words with the geometry stripped.
--  * @paste@ -- the text a Degree Works web worksheet actually yields when it is selected in a
--    browser and pasted: headings printed twice, one field per line, a tab-separated column
--    header with no table under it. 'webAuditTests' spells out the whole list.
registeredFixtures :: [(String, String)]
registeredFixtures =
  [ ("jules-nakamura-undeclared", "cells")
  , ("mina-okafor-media", "cells")
  , ("noor-velasco-webpaste", "paste")
  , ("priya-raman-inprogress", "cells")
  , ("rafa-delacroix-theatre", "cells")
  , ("sam-ortega-stem", "cells")
  , ("terrence-ngo-nearly-done", "cells")
  , ("wren-castellanos-truncated", "paste")
  ]

slotRules :: [SlotRule]
slotRules = unsafePerformIO (loadSlotRules (slotRulesPath testData))
{-# NOINLINE slotRules #-}

webAuditOf :: FilePath -> String
webAuditOf d = unsafePerformIO (readFile (d ++ "/audit-web.txt"))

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
    rendered = renderPlan (wTermNames (caWorld ca)) (caPlan ca)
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
-- the audit text each fixture carries
--
-- The planner never reads these files; @Ingest.Audit@ does. They are here because a fixture's
-- audit is only worth having while it still has the quirks it was written for, and nothing else
-- in the suite would notice them going.

-- | The three status phrases a Degree Works worksheet prints, longest first so that a shorter one
-- cannot match inside a longer.
statusPhrases :: [String]
statusPhrases =
  [ "When the in-progress classes are completed this requirement should be complete"
  , "Requirement is complete"
  , "Not complete"
  ]

substringIndex :: String -> String -> Maybe Int
substringIndex needle hay =
  case [i | (i, t) <- zip [0 :: Int ..] (tails hay), needle `isPrefixOf` t] of
    i : _ -> Just i
    [] -> Nothing

trimEnd :: String -> String
trimEnd = reverse . dropWhile isSpace . reverse

-- | A status line, split into the heading before the phrase, the phrase, and whatever was glued
-- on after it -- which is either nothing (the heading repeats on the next line) or the heading
-- again with no separator at all.
splitStatus :: String -> Maybe (String, String, String)
splitStatus line = case [(p, i) | p <- statusPhrases, Just i <- [substringIndex p line]] of
  (p, i) : _ -> Just (trimEnd (take i line), p, drop (i + length p) line)
  [] -> Nothing

-- | A course code as a Degree Works audit prints it. After @F@ there are always four characters:
-- three digits and a letter, three digits and the @.@ that stands for "no letter suffix", or two
-- digits and two letters. C-ID numbers are printed as they are.
auditCode :: String -> Bool
auditCode ('F' : rest) = case span isDigit rest of
  (d, ".") -> length d == 3
  (d, t@[_]) -> length d == 3 && all isUpper t
  (d, t@[_, _]) -> length d == 2 && all isUpper t
  _ -> False
auditCode ('C' : rest) = case splitAt 4 rest of
  (d, t) -> length d == 4 && all isDigit d && all isUpper t && length t <= 1
auditCode _ = False

splitOnOr :: String -> [String]
splitOnOr s = case substringIndex " or " s of
  Just i -> take i s : splitOnOr (drop (i + 4) s)
  Nothing -> [s]

-- | The alternatives of a @N Class(es) in …@ payload.
alternatives :: String -> Maybe [String]
alternatives line = case words line of
  n : kind : "in" : _
    | all isDigit n, kind `elem` ["Class", "Classes"] ->
        Just (splitOnOr (drop (length n + length kind + 5) line))
  _ -> Nothing

-- | The nine-line course records in a paste, and how many were cut short by a truncation.
pasteRecords :: [String] -> ([PasteRecord], Int)
pasteRecords = go
  where
    opensRecord l = case words l of
      [_, c] -> auditCode c
      _ -> False
    go [] = ([], 0)
    go ls@(l : rest)
      | not (opensRecord l) = go rest
      | length ls < 9 = ([], 1)
      | otherwise =
          let r = PasteRecord l (ls !! 2) (ls !! 4) (ls !! 6) (ls !! 8)
              (more, cut) = go (drop 9 ls)
          in (r : more, cut)

parenthesised :: String -> Bool
parenthesised s = take 1 s == "(" && take 1 (reverse s) == ")"

tabHeader :: String
tabHeader = "Course\tTitle\tGrade\tUnits\tTerm\tRepeated"

-- | Everything the web paste of a real Degree Works worksheet does that the printed worksheet
-- does not. Each of these cost the parser a bug, so each is pinned.
pasteShape :: WebPaste -> String -> Assertion
pasteShape wp text = problems $ concat
  [ [ "the first line must be the bracketed preamble, not " ++ show (take 1 ls)
    | not (any (`isInfixOf` firstLine) ["All Courses must be completed with a Grade of 'C' or better"])
        || take 1 firstLine /= "[" ]
  , [ "the file has " ++ show (length ls) ++ " lines; the fixture says " ++ show (wpLines wp)
    | length ls /= wpLines wp ]
  , [ "the fixture says trailing newline " ++ show (wpTrailingNewline wp) ++ "; the file disagrees"
    | ("\n" `isSuffix` text) /= wpTrailingNewline wp ]
  , [ "a truncated paste must not end with a newline" | wpTruncated wp, "\n" `isSuffix` text ]
    -- every status line repeats its heading, one way or the other, and both ways occur
  , [ "line " ++ show n ++ " glues " ++ show dup ++ " after its status, but the heading is "
        ++ show heading
    | (n, l) <- numbered, Just (heading, _, dup) <- [splitStatus l], not (null dup), dup /= heading ]
  , [ "line " ++ show n ++ " ends in a status phrase but line " ++ show (n + 1)
        ++ " is not the heading " ++ show heading
    | (n, l) <- numbered, Just (heading, _, dup) <- [splitStatus l], null dup
    , n + 1 < length ls, ls !! (n + 1) /= heading ]
  , [ "no status line glues its heading straight back on with no separator" | glued == 0 ]
  , [ "no status line repeats its heading on the following line" | split == 0 ]
  , [ "the status phrase " ++ show p ++ " never appears" | p <- statusPhrases, p `notElem` phrases ]
  , [ "the fixture counts " ++ show (wpBlocks wp) ++ " requirement blocks; the file has "
        ++ show (length statusLines)
    | length statusLines /= wpBlocks wp ]
  , [ "the fixture counts " ++ show (wpRepeats wp) ++ " heading repeats; the file has " ++ show split
    | split /= wpRepeats wp ]
    -- the tab-separated header survives the copy, the table under it does not
  , [ "the tab-separated column header never appears" | null tabs ]
  , [ "the fixture counts " ++ show (wpTabHeaders wp) ++ " tab headers; the file has "
        ++ show (length tabs)
    | length tabs /= wpTabHeaders wp ]
  , [ "line " ++ show n ++ ": a tab header must be followed by a non-blank, untabbed line"
    | n <- tabs, n + 1 < length ls, let next = ls !! (n + 1), null next || '\t' `elem` next ]
  , [ "line " ++ show n ++ " has a tab but is not the column header" | (n, l) <- numbered
    , '\t' `elem` l, l /= tabHeader ]
    -- "Still needed:" alone, one blank, exactly one payload
  , [ "line " ++ show n ++ ": 'Still needed:' must be followed by one blank line and one payload"
    | (n, "Still needed:") <- numbered
    , n + 2 >= length ls || not (null (ls !! (n + 1))) || null (ls !! (n + 2)) ]
  , [ "no 'Still needed:' line at all" | "Still needed:" `notElem` ls ]
  , [ "the fixture lists " ++ show (length (wpStillNeeded wp)) ++ " alternation lists; the file has "
        ++ show (length listed)
    | map fst listed /= wpStillNeeded wp ]
  , [ "the fixture lists " ++ show (wpCrossRefs wp) ++ " cross-references; the file has "
        ++ show crossRefs
    | crossRefs /= wpCrossRefs wp ]
    -- alternation lists: sticky departments and all three code shapes
  , [ show alt ++ " in " ++ show l ++ " is not a (DEPT )?CODE alternative"
    | (l, alts) <- listed, alt <- alts, not (okAlternative alt) ]
  , [ "the first alternative of " ++ show l ++ " carries no department"
    | (l, alt : _) <- listed, length (words alt) /= 2 ]
  , [ "no bare alternative inherits the department named before it" | sticky == 0 ]
  , [ "no two-digit two-letter short form (F01AH) in any list" | shortForm == 0 ]
  , [ "no trailing-period code sits mid-line in front of ' or '" | periodMidLine == 0 ]
    -- course records: one field per line, parenthesised units exactly when the grade is IP
  , [ "the fixture declares " ++ show (length (wpRecords wp)) ++ " course records; the file has "
        ++ show (length records)
    | length records /= length (wpRecords wp) ]
  , [ "record " ++ prCode r ++ " reads " ++ show r ++ ", not " ++ show want
    | (r, want) <- zip records (wpRecords wp), r /= want ]
  , [ "record " ++ prCode r ++ ": grade " ++ show (prGrade r) ++ " and units "
        ++ show (prUnits r) ++ " disagree about being in progress"
    | r <- records, (prGrade r == "IP") /= parenthesised (prUnits r) ]
  , [ "the fixture says " ++ show (wpCutShort wp) ++ " record(s) were cut short; the file has "
        ++ show cutShort
    | cutShort /= wpCutShort wp ]
  , [ "no course record is in progress" | not (wpTruncated wp), "IP" `notElem` map prGrade records ]
    -- the conditions blocks, in both of their wordings
  , [ "no 'Unmet conditions' block" | "Unmet conditions for this set of requirements:" `notElem` ls ]
  , [ "no credits-range shortfall sentence"
    | not (any (\l -> "credits are required. You currently have " `isInfixOf` l) ls) ]
  , [ "no units shortfall sentence"
    | not (any (\l -> "units are required. You currently have " `isInfixOf` l) ls) ]
  , [ "no GPA sentence" | not (any ("Your GPA is " `isPrefixOf`) ls) ]
    -- the hyphen spacing the worksheet is not consistent about, where the paste runs far enough
    -- to print both kinds
  , [ "every area heading spaces its hyphen the same way; the worksheet does not"
    | not (wpTruncated wp)
    , not (any (" - " `isInfixOf`) areaHeadings) || null tightHyphens ]
  ]
  where
    ls = lines text
    numbered = zip [0 :: Int ..] ls
    firstLine = case ls of
      l : _ -> l
      [] -> ""
    isSuffix suf s = reverse suf `isPrefixOf` reverse s
    statusLines = [(n, l) | (n, l) <- numbered, Just _ <- [splitStatus l]]
    glued = length [() | (_, l) <- statusLines, Just (_, _, dup) <- [splitStatus l], not (null dup)]
    split = length
      [ ()
      | (n, l) <- statusLines, Just (heading, _, dup) <- [splitStatus l], null dup
      , n + 1 < length ls, ls !! (n + 1) == heading ]
    phrases = nub [p | (_, l) <- statusLines, Just (_, p, _) <- [splitStatus l]]
    tabs = [n | (n, l) <- numbered, l == tabHeader]
    listed = [(l, alts) | l <- ls, Just alts <- [alternatives l]]
    crossRefs = [l | l <- ls, "See " `isPrefixOf` l, " section" `isSuffix` l]
    (records, cutShort) = pasteRecords ls
    okAlternative alt = case words alt of
      [c] -> auditCode c
      [d, c] -> all (\ch -> isUpper ch || ch == '_') d && auditCode c
      _ -> False
    sticky = length [() | (_, alts) <- listed, alt <- drop 1 alts, length (words alt) == 1]
    shortForm = length
      [ () | (_, alts) <- listed, alt <- alts, let c = last (words alt)
      , take 1 c == "F", length c == 5, all isDigit (take 2 (drop 1 c)), all isUpper (drop 3 c) ]
    periodMidLine = length
      [ () | (_, alts) <- listed, alt <- init' alts, take 1 (reverse (last (words alt))) == "." ]
    init' xs = if null xs then [] else init xs
    areaHeadings = [h | (_, l) <- statusLines, Just (h, _, _) <- [splitStatus l], "AREA " `isPrefixOf` h]
    tightHyphens = [h | h <- areaHeadings, not (" - " `isInfixOf` h)]

-- | What the tidy one-cell-per-line export pins, which is the absence of the paste's quirks: no
-- tab anywhere, and no line where a requirement label and its status sit together.
cellsShape :: String -> Assertion
cellsShape text = problems $ concat
  [ ["line " ++ show n ++ " contains a tab" | (n, l) <- numbered, '\t' `elem` l]
  , [ "line " ++ show n ++ " puts a label and a status phrase on one line: " ++ show l
    | (n, l) <- numbered, Just _ <- [splitStatus l] ]
  ]
  where numbered = zip [0 :: Int ..] (lines text)

webAuditTests :: FilePath -> TestTree
webAuditTests dir = testGroup (takeFileName dir)
  [ testCase "audit-web.txt has the shape the fixture registers" $ case (mfShape mf, mfPaste mf) of
      ("paste", Just wp) -> pasteShape wp text
      ("paste", Nothing) ->
        problems ["the fixture registers the paste shape but carries no web_paste block"]
      ("cells", Just _) ->
        problems ["the fixture registers the cells shape but carries a web_paste block"]
      ("cells", Nothing) -> cellsShape text
      (other, _) -> problems ["unknown web audit shape " ++ show other]
  ]
  where
    mf = manifestOf dir
    text = webAuditOf dir

-- ---------------------------------------------------------------------------------------------
-- what today's parser does with those files
--
-- A fixture that claims the parser cannot read it has to be able to show that, or the claim rots
-- the moment the parser improves. So the claim is executable: while @parser_reads_it@ is false,
-- @Ingest.Audit@ must really refuse the paste and recover no course history from it. When the
-- parser learns the shape, these tests fail until the fixture is told so -- and then the same
-- block of figures becomes what the parser is held to.

parserBaselineTests :: FilePath -> TestTree
parserBaselineTests dir = testGroup (takeFileName dir) $ case mfPaste mf of
  Nothing -> [testCase "nothing to say: this fixture is not in the paste shape" (pure ())]
  Just wp
    | not (wpParsed wp) ->
        [ testCase "today's parser refuses this paste, which is what makes it a failing test" $
            problems $
              [ "Ingest.Audit.requirementSlots read " ++ show (length ss)
                  ++ " slot(s) out of a paste the fixture says it cannot read. The parser has "
                  ++ "learned the shape: set web_paste.parser_reads_it to true in "
                  ++ dir ++ "/fixture.json."
              | Right ss <- [requirementSlots slotRules text] ]
              ++ [ "Ingest.Audit.parseRows recovered " ++ show (length rows)
                     ++ " course row(s) from a paste the fixture says it cannot read"
                 | let rows = fst (parseRows text), not (null rows) ]
        ]
    | otherwise ->
        [ testCase "the parser reads every requirement the paste lists" $ problems $
            case requirementSlots slotRules text of
              Left err -> ["requirementSlots: " ++ err]
              Right ss ->
                let have = S.fromList (concatMap slCodes ss)
                    wanted = nub [c | l <- wpStillNeeded wp, Just alts <- [alternatives l]
                                    , c <- stickyCodes alts]
                in [ "the paste lists " ++ c ++ " but no parsed slot does" | c <- wanted
                   , not (any (c `elem`) (map slCodes ss)) ]
                   ++ [ "no slot has any code at all" | S.null have ]
        , testCase "the parser reads every course record the paste prints" $ problems $
            let rows = fst (parseRows text)
                printed = [rwSubject r ++ " " ++ rwNumber r | r <- rows]
            in [ "the paste prints " ++ show (length (wpRecords wp)) ++ " record(s); parseRows "
                   ++ "found " ++ show (length rows)
               | length rows /= length (wpRecords wp) ]
               -- the paste spells a record "MDIA F001."; the planner spells it "MDIA 1", so the
               -- comparison has to go through the same resolver the requirement lists use.
               ++ [ "record " ++ prCode r ++ ", which the planner spells " ++ show spelled
                      ++ ", is not among the rows parsed: " ++ unwords printed
                  | r <- wpRecords wp, spelled <- stickyCodes [prCode r]
                  , spelled `notElem` printed ]
        ]
  where
    mf = manifestOf dir
    text = webAuditOf dir

-- | The codes an alternation list names, as the rest of the planner spells them: each bare
-- alternative resolved against the department most recently printed before it, the @F@ and its
-- padding zeros dropped, the @.@ sentinel dropped, and @C_S@ read back as the two-word subject
-- @C S@.
stickyCodes :: [String] -> [String]
stickyCodes = go ""
  where
    go _ [] = []
    go dept (alt : rest) = case words alt of
      [d, c] -> normalise d c : go d rest
      [c] | not (null dept) -> normalise dept c : go dept rest
      _ -> go dept rest
    normalise dept code = map (\ch -> if ch == '_' then ' ' else ch) dept ++ " " ++ number code
    number ('F' : rest) = dropWhile (== '0') (takeWhile (/= '.') rest)
    number other = other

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
  , testCase "the fixtures on disk are exactly the ones registered here" $
      problems $
        [ "registered but not on disk: " ++ s
        | s <- map fst registeredFixtures, s `notElem` map takeFileName fixtureDirs ]
        ++ [ "on disk but not registered in InvariantSpec.registeredFixtures: " ++ s
           | s <- map takeFileName fixtureDirs, s `notElem` map fst registeredFixtures ]
        ++ [ takeFileName d ++ " is registered as the " ++ show want ++ " web audit shape but "
               ++ "its manifest says " ++ show (mfShape (manifestOf d))
           | d <- fixtureDirs, Just want <- [lookup (takeFileName d) registeredFixtures]
           , want /= mfShape (manifestOf d) ]
  , testGroup "every programme file" (map programFileTests catalogSlugs)
  , testGroup "every student, planned" [caseTests d s | (d, s) <- casePairs]
  , testGroup "every student's web audit keeps its shape" (map webAuditTests fixtureDirs)
  , testGroup "what Ingest.Audit does with a web paste today" (map parserBaselineTests fixtureDirs)
  , testCase "every fixture's own programme is one the data directory records" $
      problems
        [ mfName (manifestOf d) ++ " declares the programme " ++ show (mfProgram (manifestOf d))
            ++ ", which is not in " ++ programsDir testData
        | d <- fixtureDirs, mfProgram (manifestOf d) `notElem` catalogSlugs ]
  ]
