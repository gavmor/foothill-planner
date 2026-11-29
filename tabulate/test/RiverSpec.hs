module RiverSpec (riverTests) where

import TestPaths (foothillXml, ucscXml, private)
import Data.List (findIndex, isInfixOf, isPrefixOf)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

import Capacity (Capacity (..))
import Data.Maybe (fromMaybe)
import PlanReport (World (..), horizonTerms, horizonTermsFor, loadWorld, programSlots, scenario, withCap)
import Planner (Config (..), Pick (..), Plan (..), expand, plan, planRolling)
import Requirements (Prefs (..))
import Schedule (Offering (..))
import River
import Route (degreeUnits)
import Sankey
import SankeySvg (Annotation (..), Color (..), Label (..), Style (..))

load :: String -> String -> IO River
load prog name = do
  w <- withCap 12 <$> loadWorld "../data" foothillXml ucscXml (horizonTerms "../data")
  buildRiver w "../data" (prog, name)

-- The plan for a programme through the horizon, and the unit cap it was planned under.
rolling :: String -> IO (Double, Plan)
rolling prog = do
  w <- withCap 12 <$> loadWorld "../data" foothillXml ucscXml (horizonTerms "../data")
  ms <- programSlots w "../data" prog
  let (cfg, _) = scenario w ms False
  pure (pMaxUnits (wPrefs w), planRolling 2 cfg)

-- The same, if Foothill accepts the UCSC courses its equivalency list matches.
loadAccepting :: String -> String -> IO River
loadAccepting prog name = do
  w <- withCap 12 <$> loadWorld "../data" foothillXml ucscXml (horizonTerms "../data")
  buildRiverAccepting w "../data" (prog, name)

-- A small ladder by hand: 70 of 90 units earned, 20 to go over three quarters, the last one projected.
tiny :: River
tiny = River "Test" 70 20 [] []
  [ Slice "Winter 2027" [("AA 1", 5), ("BB 1", 5)] 0 False
  , Slice "Spring 2027" [("CC 1", 4)] 0 False
  , Slice "Fall 2027" [] 6 True ]
  [("AA 1", "CC 1")]
  "Fall 2027" [] Nothing [3, 2, 1, 0] []

-- The same, with the 70 units already earned drawn as two quarters of history.
tinyHistory :: River
tinyHistory = tiny
  { rvPast = [Slice "Fall 2026" [("ZZ 1", 30)] 0 False, Slice "Winter 2026" [("YY 1", 40)] 0 False] }

-- And a UCSC transcript from long before: 25 units that Foothill has not ruled on.
tinyUcsc :: River
tinyUcsc = tinyHistory
  { rvUcsc = [Slice "Fall 2008" [("UU 1", 10)] 0 False, Slice "Winter 2009" [("VV 1", 15)] 0 False] }

-- The optimistic reading: Foothill accepts UU 1 (10 units) but not VV 1. 60 Foothill units plus those 10
-- make the 70 held, so 20 are still to go.
tinyAccepted :: River
tinyAccepted = tinyUcsc
  { rvPast = [Slice "Fall 2026" [("ZZ 1", 30)] 0 False, Slice "Winter 2026" [("YY 1", 30)] 0 False]
  , rvAccepted = ["UU 1"]
  , rvNote = Just "Optimistic: assumes Foothill accepts UU 1" }

riverTests :: TestTree
riverTests = testGroup "Credit ladder"
  [ private "engineering ladder" $ withResource (load "engineering" "Engineering AS") (const (pure ())) $ \eng -> testGroup "engineering, on the real audit"
      [ testCase "49 units to go on the audit, over eight quarters from Winter 2027: two planned from published schedules, the rest projected" $ do
          r <- eng
          assertEqual "to go" 49 (rvToGo r)
          assertEqual "earned" 41 (rvEarned r)
          assertEqual "first quarters" ["Winter 2027", "Spring 2027", "Fall 2027"] (take 3 (map scQuarter (rvSlices r)))
          assertEqual "projected" ([False, False] ++ replicate (length (rvSlices r) - 2) True) (map scProjected (rvSlices r))
      , testCase "no quarter is over the 12-unit cap, none is empty, and every class is named: no filler" $ do
          r <- eng
          assertEqual "over" [] [s | s <- rvSlices r, sliceUnits s > 12]
          assertEqual "empty" [] [s | s <- rvSlices r, null (scCourses s)]
          assertEqual "filler" [] [s | s <- rvSlices r, scOther s > 0]
      , testCase "planned quarters name their courses" $ do
          r <- eng
          assertEqual "winter" ["MATH 48C", "ENGL C1000"] (map fst (scCourses (head (rvSlices r))))
          assertEqual "spring" ["MATH 1A", "ENGL C1003"] (map fst (scCourses (rvSlices r !! 1)))
      , testCase "it is not finished in eight quarters: the requirements still open are named, and the finish says so" $ do
          r <- eng
          assertBool "some open" (not (null (rvOpenSlots r)))
          assertEqual "finish" "after Spring 2029" (rvFinish r)
      , testCase "requirements left: counted today and after each quarter, only ever falling, ending at what is open" $ do
          r <- eng
          assertEqual "one more than the quarters" (length (rvSlices r) + 1) (length (rvOpen r))
          assertBool "falling" (and (zipWith (>=) (rvOpen r) (tail (rvOpen r))))
          assertBool "something done" (head (rvOpen r) > last (rvOpen r))
          assertEqual "ends at what is open" (length (rvOpenSlots r)) (last (rvOpen r))
      , testCase "the whole transcript comes first: every earned unit, in the quarters it was earned" $ do
          r <- eng
          assertBool "some history" (not (null (rvPast r)))
          assertEqual "all 41 earned units" (rvEarned r) (sum (map sliceUnits (rvPast r)))
          assertBool "none projected" (not (any scProjected (rvPast r)))
          assertBool "no empty quarters" (all ((> 0) . sliceUnits) (rvPast r))
      , testCase "the UCSC transcript is there too: every earned unit, in its own quarters" $ do
          r <- eng
          assertBool "some" (not (null (rvUcsc r)))
          assertEqual "70 units" 70 (sum (map sliceUnits (rvUcsc r)))
          assertEqual "first quarter" "Fall 2008" (scQuarter (head (rvUcsc r)))
      , testCase "the columns run in time: Foothill 2007, UCSC 2008 to 2010, Foothill 2024 on" $ do
          r <- eng
          let names = map (scQuarter . snd) (riverColumns r)
          assertEqual "first three" ["Summer 2007", "Fall 2008", "Winter 2009"] (take 3 names)
          assertEqual "UCSC then Foothill again" ("Winter 2024" `elem` names) True
          assertBool "UCSC comes before Foothill 2024"
            (length (takeWhile (/= "Winter 2024") names) > length (takeWhile (/= "Fall 2008") names))
      , testCase "a course you already hold unlocks one you will take" $ do
          r <- eng
          assertBool "48B -> 48C" (("MATH 48B", "MATH 48C") `elem` rvLadder r)
      , testCase "the math ladder: each course points at the one it unlocks" $ do
          r <- eng
          let rungs = [("MATH 48C", "MATH 1A"), ("MATH 1A", "MATH 1B"), ("MATH 1B", "MATH 1C")]
          assertEqual "missing" [] [e | e <- rungs, e `notElem` rvLadder r]
      , testCase "every rung climbs: from an earlier quarter to a later one, between named courses" $ do
          r <- eng
          let quarterOf c = findIndex (any ((== c) . fst) . scCourses) (rvPast r ++ rvSlices r)
          assertBool "named" (and [quarterOf x /= Nothing && quarterOf y /= Nothing | (x, y) <- rvLadder r])
          assertBool "forward" (and [a < b | (x, y) <- rvLadder r, Just a <- [quarterOf x], Just b <- [quarterOf y]])
      ]
  , private "planning through the horizon" $ testGroup "planning through the horizon, a term at a time"
      [ testCase "when the window covers every term it is just the plan" $ do
          w <- loadWorld "../data" foothillXml ucscXml (take 2 (horizonTerms "../data"))
          ms <- programSlots w "../data" "theatre"
          let (cfg, _) = scenario w ms False
              summary p = ([(pkTerm k, ofId (pkOffer k)) | k <- plPicks p], plUnits p)
          assertEqual "same" (summary (plan cfg)) (summary (planRolling 2 cfg))
      , withResource (rolling "theatre") (const (pure ())) $ \res -> testCase "theatre over eight quarters: no course is taken twice, and nothing is over the cap" $ do
          (cap, p) <- res
          let ids = map (ofId . pkOffer) (plPicks p)
          assertEqual "duplicates" [] [i | (n, i) <- zip [0 :: Int ..] ids, i `elem` take n ids]
          assertEqual "over the cap" [] [u | u <- plUnits p, u > cap]
      , withResource (rolling "engineering") (const (pure ())) $ \res -> testGroup "engineering over eight quarters"
          [ testCase "it finishes, with picks in the quarters and never more than the cap in one" $ do
              (cap, p) <- res
              assertBool "picks" (not (null (plPicks p)))
              assertBool "terms in range" (all ((`elem` [0 .. 7]) . pkTerm) (plPicks p))
              assertEqual "over the cap" [] [u | u <- plUnits p, u > cap]
              assertEqual "a unit total for every quarter" 8 (length (plUnits p))
          , testCase "no course is taken twice" $ do
              (_, p) <- res
              let ids = map (ofId . pkOffer) (plPicks p)
              assertEqual "duplicates" [] [i | (n, i) <- zip [0 :: Int ..] ids, i `elem` take n ids]
          , testCase "every slot is either filled or still open: nothing is lost between windows" $ do
              (_, p) <- res
              w <- withCap 12 <$> loadWorld "../data" foothillXml ucscXml (horizonTerms "../data")
              ms <- programSlots w "../data" "engineering"
              let (cfg, _) = scenario w ms False
              assertEqual "slots" (length (expand (cfgPrefs cfg) (cfgSlots cfg))) (length (plFills p) + length (plUnfilled p))
          , testCase "the calculus climbs in order: each course comes after the one before it, and none is taken twice" $ do
              (_, p) <- res
              let termOf c = [pkTerm k | k <- plPicks p, ofId (pkOffer k) == c]
                  taken = [t | c <- ["MATH 1A", "MATH 1B", "MATH 1C", "MATH 1D"], t <- termOf c]
              assertEqual "once each" [] [c | c <- ["MATH 1A", "MATH 1B", "MATH 1C", "MATH 1D"], length (termOf c) > 1]
              assertBool "in order" (and (zipWith (<) taken (drop 1 taken)))
          ]
      ]
  , private "the horizon" $ testGroup "the horizon: eight quarters, six of them standing in for schedules not yet published"
      [ testCase "the quarters, in order, with the earlier year's schedule standing in for each unpublished one" $ do
          let terms = horizonTerms "../data"
          assertEqual "names" ["Winter 2027", "Spring 2027", "Fall 2027", "Winter 2028", "Spring 2028", "Fall 2028", "Winter 2029", "Spring 2029"] (map fst terms)
          assertEqual "files" (map (\t -> "../data/schedule-" ++ t ++ ".json") ["2027W", "2027S", "2025F", "2027W", "2027S", "2025F", "2027W", "2027S"]) (map snd terms)
      , testCase "a longer horizon continues the pattern: Winter, Spring, Fall, each year" $ do
          let terms = horizonTermsFor 11 "../data"
          assertEqual "last three" ["Fall 2029", "Winter 2030", "Spring 2030"] (drop 8 (map fst terms))
          assertEqual "same as the eight" (horizonTerms "../data") (take 8 terms)
      , testCase "the cap is what the record supports, unless preferences set one (12 when the record cannot say)" $ do
          w <- loadWorld "../data" foothillXml ucscXml (horizonTerms "../data")
          assertEqual "cap" (fromMaybe 12 (capUnits (wCapacity w))) (pMaxUnits (wPrefs w))
          assertBool "terms considered" (not (null (capTerms (wCapacity w))))
      , testCase "every schedule file is there and loads" $ do
          w <- loadWorld "../data" foothillXml ucscXml (horizonTerms "../data")
          assertEqual "terms" 8 (length (wOfferings w))
          assertBool "each has courses" (all (not . null) (wOfferings w))
      ]
  , private "optimistic ladder" $ withResource (load "engineering" "Engineering AS") (const (pure ())) $ \asIs -> withResource (loadAccepting "engineering" "Engineering AS") (const (pure ())) $ \opt -> testGroup "engineering, if Foothill accepts the UCSC courses its list matches"
      [ testCase "only the courses the assumptions file names, and which you passed, are accepted" $ do
          r <- opt
          assertEqual "accepted" ["KRSG 80A", "WRIT 2", "PHIL 9"] (rvAccepted r)
          assertBool "each is on the UCSC transcript" (all (`elem` concatMap (map fst . scCourses) (rvUcsc r)) (rvAccepted r))
      , testCase "their units count as earned, so fewer are to go" $ do
          a <- asIs
          r <- opt
          let acceptedUnits = sum [u | s <- rvUcsc r, (c, u) <- scCourses s, c `elem` rvAccepted r]
          assertBool "some units" (acceptedUnits > 0)
          assertEqual "earned" (rvEarned a + acceptedUnits) (rvEarned r)
          assertEqual "to go" (degreeUnits - rvEarned r) (rvToGo r)
      , testCase "fewer requirements are left open than as is, and it says what it assumes" $ do
          a <- asIs
          r <- opt
          assertBool "no more open" (length (rvOpenSlots r) <= length (rvOpenSlots a))
          assertBool "a note" (rvNote r /= Nothing)
          assertEqual "as is has none" Nothing (rvNote a)
      , testCase "the equivalent course unlocks what needs it: WRIT 2 or KRSG 80A points at a later English class" $ do
          r <- opt
          assertBool "a rung from UCSC" (any ((`elem` rvAccepted r) . fst) (rvLadder r))
      ]
  , private "theatre ladder" $ withResource (load "theatre" "Theatre AA-T") (const (pure ())) $ \th -> testGroup "theatre, on the real audit"
      [ testCase "every requirement is met by Spring 2029, in eight quarters, and the units come to more than 90" $ do
          r <- th
          assertEqual "open" [] (rvOpenSlots r)
          assertEqual "finish" "Spring 2029" (rvFinish r)
          assertEqual "quarters" 8 (length (rvSlices r))
          assertBool "over 90" (rvEarned r + sum (map sliceUnits (rvSlices r)) >= degreeUnits)
      , testCase "no quarter is over the cap, and every class is named" $ do
          r <- th
          assertEqual "over" [] [s | s <- rvSlices r, sliceUnits s > 12]
          assertEqual "filler" [] [s | s <- rvSlices r, scOther s > 0]
      , testCase "the requirements left reach nothing" $ do
          r <- th
          assertEqual "last" 0 (last (rvOpen r))
      ]
  , testGroup "the graph"
      [ testCase "one bar of earned credits per column, with the quarter's classes above it" $ do
          let (ns, _) = riverGraph tiny
          assertEqual "ids" ["B:1", "B:2", "B:3", "B:4", "C:1:AA 1", "C:1:BB 1", "C:2:CC 1", "C:3:electives"] (map snId ns)
          assertEqual "layers" [0, 1, 2, 3, 0, 0, 1, 2] (map snLayer ns)
      , testCase "no class is a dead end: each drops its units into the credits earned after it" $ do
          let (_, ls) = riverGraph tiny
          assertEqual "targets" ["B:2", "B:2", "B:3", "B:4"] [slTarget l | l <- ls, take 2 (slSource l) == "C:"]
          assertEqual "units" [5, 5, 4, 6] [slValue l | l <- ls, take 2 (slSource l) == "C:"]
      , testCase "credits accumulate: what is earned carries forward and grows" $ do
          let (_, ls) = riverGraph tiny
          assertEqual "carried" [70, 80, 84] [slValue l | l <- ls, take 2 (slSource l) == "B:"]
      , testCase "units are conserved at every bar" $ do
          let (_, ls) = riverGraph tiny
              inflow n = sum [slValue l | l <- ls, slTarget l == n]
              outflow n = sum [slValue l | l <- ls, slSource l == n]
          assertEqual "B:1 out" 70 (outflow "B:1")
          assertEqual "B:2 in" 80 (inflow "B:2")
          assertEqual "B:3 in" 84 (inflow "B:3")
          assertEqual "B:4 in: the degree" 90 (inflow "B:4")
      , testCase "accepted UCSC classes join the earned bar; the rest still end in the pending bar" $ do
          let (ns, ls) = riverGraph tinyAccepted
              inflow n = sum [slValue l | l <- ls, slTarget l == n]
          assertEqual "UU 1 earns" ["B:2"] [slTarget l | l <- ls, slSource l == "C:1:UU 1"]
          assertEqual "VV 1 waits" ["U:3"] [slTarget l | l <- ls, slSource l == "C:2:VV 1"]
          assertEqual "pending holds only VV 1" 15 (inflow "U:3")
          assertEqual "only one pending bar" ["U:3"] [snId n | n <- ns, take 2 (snId n) == "U:"]
      , testCase "with UU 1 accepted the earned bars still end at the whole degree" $ do
          let (ns, ls) = riverGraph tinyAccepted
              p = either error id (layout (defaultParams (100, 100, 900, 500)) ns ls)
              heights = [pnValue n | n <- pdNodes p, take 2 (pnId n) == "B:"]
          assertEqual "degree" 90 (last heights)
          assertBool "never shrinks" (and (zipWith (<=) heights (tail heights)))
      , testCase "UCSC credit is applied to what was held: the bars count it" $ do
          let (_, ls) = riverGraph tinyAccepted
          assertBool "no zero flows" (all ((> 0) . slValue) ls)
      , testCase "UCSC classes feed only UCSC bars: not counted until Foothill rules" $ do
          let (ns, ls) = riverGraph tinyUcsc
              inflow n = sum [slValue l | l <- ls, slTarget l == n]
              outflow n = sum [slValue l | l <- ls, slSource l == n]
          assertEqual "UCSC bars" ["U:2", "U:3"] [snId n | n <- ns, take 2 (snId n) == "U:"]
          assertEqual "UCSC classes feed only UCSC bars" ["U:2", "U:3"] [slTarget l | l <- ls, take 4 (slSource l) `elem` ["C:1:", "C:2:"]]
          assertEqual "the pending bar holds all 25" 25 (inflow "U:3")
          assertEqual "and nothing leaves it" 0 (outflow "U:3")
      , testCase "the earned bars ignore UCSC: still 70 held, and 90 at the degree" $ do
          let (ns, ls) = riverGraph tinyUcsc
              p = either error id (layout (defaultParams (100, 100, 900, 500)) ns ls)
              heights = [pnValue n | n <- pdNodes p, take 2 (pnId n) == "B:"]
          assertEqual "degree" 90 (last heights)
          assertBool "growing" (and (zipWith (<) heights (tail heights)))
      , testCase "history starts the bars at nothing, so the first column has no empty bar" $ do
          let (ns, ls) = riverGraph tinyHistory
          assertEqual "bars" ["B:2", "B:3", "B:4", "B:5", "B:6"] [snId n | n <- ns, take 2 (snId n) == "B:"]
          assertBool "every flow carries something" (all ((> 0) . slValue) ls)
      , testCase "history adds up to the degree: the last bar is 90 and the bars only grow" $ do
          let (ns, ls) = riverGraph tinyHistory
              p = either error id (layout (defaultParams (100, 100, 900, 500)) ns ls)
              heights = [pnValue n | n <- pdNodes p, "B:" `isPrefixOf` pnId n]
          assertEqual "degree" 90 (last heights)
          assertBool "growing" (and (zipWith (<) heights (tail heights)))
      , testCase "the last bar is the whole degree, and the bars only ever grow" $ do
          let heights = [pnValue n | n <- pdNodes placedTiny, "B:" `isPrefixOf` pnId n]
          assertEqual "degree" 90 (last heights)
          assertBool "strictly growing" (and (zipWith (<) heights (tail heights)))
      ]
  , testGroup "the rungs"
      [ testCase "a thin line runs from a class to the one it unlocks, edge to edge" $ do
          let rungs = [l | l <- pdLinks (riverPlaced tiny placedTiny), "C:" `isPrefixOf` plTarget l]
              node n = head [x | x <- pdNodes placedTiny, pnId x == n]
          assertEqual "one rung" 1 (length rungs)
          let l = head rungs
          assertEqual "source" "C:1:AA 1" (plSource l)
          assertEqual "target" "C:2:CC 1" (plTarget l)
          assertEqual "leaves the right edge" (pnX1 (node "C:1:AA 1")) (plX0 l)
          assertEqual "arrives at the left edge" (pnX0 (node "C:2:CC 1")) (plX1 l)
          assertBool "thin" (plWidth l <= 4)
      , testCase "placing rungs leaves the flows alone" $ do
          let before = pdLinks placedTiny
          assertEqual "flows" before (take (length before) (pdLinks (riverPlaced tiny placedTiny)))
      ]
  , testGroup "on the page"
      [ private "engineering animation captions" $ withResource (load "engineering" "Engineering AS") (const (pure ())) $ \eng -> testCase "engineering: every caption fits the page, by an estimate of its width" $ do
          r <- eng
          assertEqual "overflowing" [] (overflowing r)
      , private "theatre animation captions" $ withResource (load "theatre" "Theatre AA-T") (const (pure ())) $ \th -> testCase "theatre: every caption fits the page, by an estimate of its width" $ do
          r <- th
          assertEqual "overflowing" [] (overflowing r)
      ]
  , testGroup "looking forward from today"
      [ testCase "history and UCSC are dropped; the quarters ahead and the credits held stay" $ do
          let r = fromToday tinyUcsc
          assertEqual "past" [] (rvPast r)
          assertEqual "ucsc" [] (rvUcsc r)
          assertEqual "ahead" (rvSlices tinyUcsc) (rvSlices r)
          assertEqual "earned" 70 (rvEarned r)
          assertEqual "to go" 20 (rvToGo r)
      , testCase "the first bar is everything you hold today, and the ladder grows from there to 90" $ do
          let (ns, ls) = riverGraph (fromToday tinyUcsc)
              p = either error id (layout (defaultParams (100, 100, 900, 500)) ns ls)
              heights = [pnValue n | n <- pdNodes p, take 2 (pnId n) == "B:"]
          assertEqual "ids" ["B:1", "B:2", "B:3", "B:4"] [snId n | n <- ns, take 2 (snId n) == "B:"]
          assertEqual "heights" [70, 80, 84, 90] heights
      , testCase "only rungs between quarters still shown remain" $ do
          let r = fromToday tinyUcsc { rvLadder = [("AA 1", "CC 1"), ("ZZ 1", "AA 1")] }
          assertEqual "rungs" [("AA 1", "CC 1")] (rvLadder r)
      , testCase "UCSC units not counted are mentioned in one line, not drawn" $ do
          assertEqual "note" (Just "Not counted yet: 25 UCSC units awaiting Foothill's ruling") (rvNote (fromToday tinyUcsc))
      , testCase "with no history drawn the legend does not explain colours that are not there" $ do
          let r = fromToday tinyUcsc
              (ns, ls) = riverGraph r
              p = either error id (layout (defaultParams (100, 100, 900, 500)) ns ls)
              anns = [s | AText _ _ s _ _ _ _ <- stAnnotations (riverStyle r p)]
          assertBool "no violet" (not (any ("Violet" `isInfixOf`) anns))
          assertBool "no grey" (not (any ("Grey" `isInfixOf`) anns))
          assertBool "still says pale is projected" (any ("Pale: projected" `isInfixOf`) anns)
      , testCase "an assumption already stated is kept as it is" $
          assertEqual "note" (rvNote tinyAccepted) (rvNote (fromToday tinyAccepted))
      , testCase "with no UCSC transcript there is nothing to mention" $
          assertEqual "note" Nothing (rvNote (fromToday tiny))
      ]
  , testGroup "the style"
      [ testCase "projected classes are paler than planned ones" $ do
          let st = riverStyle tiny placedTiny
              Color _ _ _ planned = stNodeFill st "C:1:AA 1"
              Color _ _ _ projected = stNodeFill st "C:3:electives"
          assertBool "paler" (projected < planned)
      , testCase "each class is captioned with its name and, beneath it, its units; free electives say so" $ do
          assertBool "named" (all (`elem` texts tiny) ["AA 1", "5u"])
          assertBool "electives" (all (`elem` texts tiny) ["electives", "6u"])
      , testCase "the credits earned so far are captioned under each bar" $
          assertBool "earned" (all (`elem` texts tiny) ["70 earned", "80 earned", "84 earned", "90 earned"])
      , testCase "each column is headed by its season and, beneath it, its year; projected ones say so" $ do
          assertBool "seasons" (all (`elem` texts tiny) ["Winter", "Spring", "Fall", "2027"])
          assertBool "projected" ("projected" `elem` texts tiny)
      , testCase "every column is headed, even the first one that has no bar yet" $ do
          let anns = [s | AText _ _ s _ _ _ _ <- stAnnotations (riverStyle tinyHistory placedHistory)]
          assertEqual "2026 twice" 2 (length (filter (== "2026") anns))
          assertEqual "2027 three times" 3 (length (filter (== "2027") anns))
      , testCase "UCSC is drawn in violet, apart from Foothill's grey and the programme's colour" $ do
          let st = riverStyle tinyUcsc placedUcsc
              rgb nid = let Color a b c _ = stNodeFill st nid in (a, b, c)
          assertBool "not Foothill's grey" (rgb "C:1:UU 1" /= rgb "C:3:ZZ 1")
          assertBool "not the programme's" (rgb "C:1:UU 1" /= rgb "C:5:AA 1")
          assertEqual "the pending bar matches" (rgb "C:1:UU 1") (rgb "U:3")
      , testCase "accepted UCSC classes are a stronger violet than pending ones, and the note is shown" $ do
          let (ns, ls) = riverGraph tinyAccepted
              p = either error id (layout (defaultParams (100, 100, 900, 500)) ns ls)
              st = riverStyle tinyAccepted p
              Color _ _ _ accepted = stNodeFill st "C:1:UU 1"
              Color _ _ _ pending = stNodeFill st "C:2:VV 1"
              anns = [s | AText _ _ s _ _ _ _ <- stAnnotations st]
          assertBool "stronger" (accepted > pending)
          assertBool "note" ("Optimistic: assumes Foothill accepts UU 1" `elem` anns)
          assertBool "15 pending" ("15 pending" `elem` anns)
      , testCase "a bar that has not changed is captioned once, not under every column it runs through" $ do
          let r = tinyUcsc { rvPast = [Slice "Summer 2007" [("XX 1", 5)] 0 False, Slice "Fall 2026" [("ZZ 1", 65)] 0 False] }
              (ns, ls) = riverGraph r
              p = either error id (layout (defaultParams (100, 100, 900, 500)) ns ls)
              anns = [s | AText _ _ s _ _ _ _ <- stAnnotations (riverStyle r p)]
          assertEqual "5 earned once" 1 (length (filter (== "5 earned") anns))
          assertBool "70 earned" ("70 earned" `elem` anns)
      , testCase "pending bars carry a bare number until the last, which says it is pending" $ do
          let anns = [s | AText _ _ s _ _ _ _ <- stAnnotations (riverStyle tinyUcsc placedUcsc)]
          assertBool "bare" ("10" `elem` anns)
          assertBool "terminal" ("25 pending" `elem` anns)
          assertBool "no 'pending' on the way" ("10 pending" `notElem` anns)
      , testCase "every UCSC column has a heading" $ do
          let anns = [s | AText _ _ s _ _ _ _ <- stAnnotations (riverStyle tinyUcsc placedUcsc)]
          assertBool "pending" ("25 pending" `elem` anns)
          assertEqual "2008 and 2009" [1, 1] [length (filter (== y) anns) | y <- ["2008", "2009"]]
      , testCase "history is drawn in its own grey, apart from the programme's colour" $ do
          let st = riverStyle tinyHistory placedHistory
              Color pr pg pb _ = stNodeFill st "C:1:ZZ 1"
              Color fr fg fb _ = stNodeFill st "C:3:AA 1"
          assertBool "different" ((pr, pg, pb) /= (fr, fg, fb))
      , testCase "the end of the ladder says when the degree is done" $
          assertBool "finish" ("Degree · Fall 2027" `elem` texts tiny)
      , testCase "rungs are drawn in a different colour from the flows" $ do
          let st = riverStyle tiny placedTiny
              rung = head [l | l <- pdLinks (riverPlaced tiny placedTiny), "C:" `isPrefixOf` plTarget l]
              flow = head [l | l <- pdLinks placedTiny, plSource l == "C:1:AA 1"]
              Color rr rg rb _ = stLinkFill st rung
              Color fr fg fb _ = stLinkFill st flow
          assertBool "different" ((rr, rg, rb) /= (fr, fg, fb))
      , testCase "nodes carry no label text of their own: the captions do the work" $
          assertEqual "empty" (Label "" "" False) (stLabel (riverStyle tiny placedTiny) "C:1:AA 1")
      ]
  ]
  where
    placedTiny = case riverGraph tiny of
      (ns, ls) -> either error id (layout (defaultParams (100, 100, 900, 500)) ns ls)
    placedHistory = case riverGraph tinyHistory of
      (ns, ls) -> either error id (layout (defaultParams (100, 100, 900, 500)) ns ls)
    placedUcsc = case riverGraph tinyUcsc of
      (ns, ls) -> either error id (layout (defaultParams (100, 100, 900, 500)) ns ls)
    texts r = [s | AText _ _ s _ _ _ _ <- stAnnotations (riverStyle r placedTiny)]
    -- captions whose estimated width (0.52 em a character) runs off a 1280 wide page
    overflowing r =
      let (ns, ls) = riverGraph r
          placed = either error id (layout (riverParams riverExtent) ns ls)
          off (AText x _ s size _ _ anchor) =
            let w = fromIntegral (length s) * size * 0.52
                (lo, hi) = case anchor of
                  "end" -> (x - w, x)
                  "middle" -> (x - w / 2, x + w / 2)
                  _ -> (x, x + w)
            in lo < 0 || hi > 1280
          off _ = False
      in [s | a@(AText _ _ s _ _ _ _) <- stAnnotations (riverStyle r placed), off a]
