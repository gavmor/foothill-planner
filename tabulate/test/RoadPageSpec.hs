module RoadPageSpec (roadPageTests) where

import TestPaths (foothillXml, ucscXml, private)
import Data.List (isInfixOf, isPrefixOf, nub, sort)

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Text.Read (readMaybe)
import Text.XML.Light

import PlanReport (horizonTerms, loadWorld, withCap)
import Programs (ProgramRef (..), auditProgram)
import River
import RoadPage
import TestPaths (programRef)

-- A fictional programme as things stand: 41 earned and 10 requirements to go, over five quarters, the last three projected.
asIs :: River
asIs = River "Theatre AA-T" 0 41 49 [] []
  [ Slice "Winter 2027" [("MATH 48C", 5), ("ENGL C1000", 5)] 0 False
  , Slice "Spring 2027" [("ENGL C1003", 5), ("THTR 20A", 4)] 0 False
  , Slice "Fall 2027" [("THTR 1", 4), ("THTR 25", 4)] 0 True
  , Slice "Winter 2028" [("THTR 45A", 4)] 0 True
  , Slice "Spring 2028" [("ANTH 2A", 4)] 3 True ]
  [("ENGL C1000", "ENGL C1003")]
  "Spring 2028" [] Nothing [10, 8, 6, 4, 2, 0] []

-- The same if Foothill accepts three UCSC courses worth 15 units: 56 counted, 8 requirements to go, three quarters.
accepting :: River
accepting = River "Theatre AA-T" 0 56 34 [] []
  [ Slice "Winter 2027" [("MATH 48C", 5), ("STAT C1000", 5)] 0 False
  , Slice "Spring 2027" [("THTR 45A", 4), ("THTR 1", 4), ("THTR 20A", 4)] 0 False
  , Slice "Fall 2027" [("THTR 25", 4)] 0 True ]
  []
  "Fall 2027" ["KRSG 80A", "WRIT 2", "PHIL 9"] (Just "Optimistic") [8, 5, 2, 0] []

-- Neither is finished: two requirements still open after Spring 2029 as things stand, one if UCSC counts.
unfinished :: River
unfinished = asIs { rvFinish = "after Spring 2029", rvOpen = [10, 8, 6, 5, 4, 2], rvOpenSlots = ["math1d", "engr10"] }

page :: RoadPage
page = RoadPage asIs accepting 12

parsedPage :: RoadPage -> IO Element
parsedPage p = maybe (assertFailure "not well-formed XML") pure (parseXMLDoc (renderRoadPage p))

allElements :: Element -> [Element]
allElements e = e : concatMap allElements (elChildren e)

named :: String -> Element -> [Element]
named n e = [x | x <- allElements e, qName (elName x) == n]

attr :: String -> Element -> Maybe String
attr k = findAttr (unqual k)

texts :: Element -> [String]
texts = map strContent . named "text"

count :: String -> Element -> Int
count s e = length (filter (== s) (texts e))

-- Bold box labels (centred, 10 pt or smaller) that would not fit a box of 78 pt less 6 pt of padding, where
-- DejaVu Sans Bold runs to about 0.62 em a character.
crowded :: Element -> [String]
crowded e =
  [ strContent t
  | t <- named "text" e
  , attr "text-anchor" t == Just "middle"
  , attr "font-weight" t == Just "bold"
  , Just size <- [attr "font-size" t >>= readMaybe :: Maybe Double]
  , size <= 10
  , fromIntegral (length (strContent t)) * size * 0.62 > 72.5 ]

-- Estimated width of a text at 0.55 em a character (DejaVu Sans is wide).
overflowing :: Double -> Double -> Element -> [String]
overflowing w h e =
  [ strContent t
  | t <- named "text" e
  , (Just x, Just size) <- [(attr "x" t >>= readMaybe, attr "font-size" t >>= readMaybe)]
  , Just y <- [attr "y" t >>= readMaybe]
  , let width = fromIntegral (length (strContent t)) * size * 0.55 :: Double
        (lo, hi) = case attr "text-anchor" t of
          Just "end" -> (x - width, x)
          Just "middle" -> (x - width / 2, x + width / 2)
          _ -> (x, x + width)
  , lo < 0 || hi > w || y > h || y < 0 ]

-- Everything a page should satisfy whatever it holds.
fitsAndReads :: Element -> IO ()
fitsAndReads e = do
  assertEqual "overflowing" [] (overflowing 612 792 e)
  assertEqual "crowded" [] (crowded e)
  assertEqual "small" [] [s | t <- named "text" e, Just s <- [attr "font-size" t >>= readMaybe :: Maybe Double], s < 8]
  let off r = case mapM (\k -> attr k r >>= readMaybe) ["x", "y", "width", "height"] :: Maybe [Double] of
        Just [x, y, w, h] -> x < 0 || y < 0 || x + w > 612 || y + h > 792
        _ -> False
  assertEqual "off the page" 0 (length (filter off (named "rect" e)))

-- The tops of the boxes (rects 40 pt tall): one per row.
rowTops :: Element -> [Double]
rowTops e = sort (nub [y | r <- named "rect" e, attr "height" r == Just "40", Just y <- [attr "y" r >>= readMaybe]])

roadPageTests :: TestTree
roadPageTests = testGroup "Road page" ([ testCase "a letter page in points, so it prints at size" $ do
      e <- parsedPage page
      assertEqual "viewBox" (Just "0 0 612 792") (attr "viewBox" e)
      assertEqual "width" (Just "612pt") (attr "width" e)
      assertEqual "height" (Just "792pt") (attr "height" e)
  , testCase "the programme is the title" $ do
      e <- parsedPage page
      assertBool "title" ("Theatre AA-T" `elem` texts e)
  , testCase "when the finishes differ, the headline says both, on two lines" $ do
      e <- parsedPage page
      assertBool "first" ("Finish Spring 2028 as things stand," `elem` texts e)
      assertBool "second" ("or Fall 2027 if Foothill accepts UCSC credit." `elem` texts e)
  , testCase "when they are the same, it says UCSC credit does not move the finish" $ do
      e <- parsedPage (RoadPage asIs accepting { rvFinish = "Spring 2028" } 12)
      assertBool "headline" ("Spring 2028 either way: accepting UCSC credit does not move the finish." `elem` texts e)
  , testCase "when neither is finished, it counts what is open and says when" $ do
      e <- parsedPage (RoadPage unfinished unfinished { rvOpen = [8, 6, 4, 3, 2, 1], rvOpenSlots = ["engr10"] } 12)
      assertBool "first" ("2 requirements still open after Spring 2029 as things stand," `elem` texts e)
      assertBool "second" ("or 1 if Foothill accepts UCSC credit." `elem` texts e)
  , testCase "when only the scenario finishes" $ do
      e <- parsedPage (RoadPage unfinished accepting 12)
      assertBool "first" ("2 requirements still open after Spring 2029 as things stand," `elem` texts e)
      assertBool "second" ("or finish Fall 2027 if Foothill accepts UCSC credit." `elem` texts e)
  , testCase "when it is the same unfinished count either way, one sentence says so" $ do
      e <- parsedPage (RoadPage unfinished unfinished 12)
      assertBool "headline" ("2 requirements still open after Spring 2029 either way." `elem` texts e)
  , testCase "it says what to register for now: the class in every plan's first quarter" $ do
      e <- parsedPage page
      assertBool "register" ("Register now: MATH 48C. It is in every plan." `elem` texts e)
  , testCase "with nothing in common there is no such line" $ do
      let other = accepting { rvSlices = (head (rvSlices accepting)) { scCourses = [("STAT C1000", 5)] } : tail (rvSlices accepting) }
      e <- parsedPage (RoadPage asIs other 12)
      assertBool "no register line" (not (any ("Register now" `isPrefixOf`) (texts e)))
  , testCase "two lanes with the same structure, each headed, and a legend for the second" $ do
      e <- parsedPage page
      assertEqual "left" 1 (count "AS THINGS STAND" e)
      assertEqual "right" 1 (count "IF UCSC CREDIT COUNTS" e)
      assertBool "legend" ("Violet boxes show what changes if Foothill accepts UCSC credit: + added, − not needed." `elem` texts e)
  , testCase "no prose is set beside the ladder" $ do
      e <- parsedPage page
      assertEqual "prose" [] (filter ("With UCSC credit" `isInfixOf`) (texts e))
      assertEqual "prose" [] (filter ("instead of" `isInfixOf`) (texts e))
  , testCase "the main lane starts from what is counted today, once, with the requirements to go" $ do
      e <- parsedPage page
      assertEqual "today" 1 (count "41 units earned today" e)
      assertEqual "to go" 1 (count "10 requirements to go" e)
  , testCase "the scenario's today is a box of the same kind: the units UCSC adds, and which courses" $ do
      e <- parsedPage page
      assertEqual "gain" 1 (count "+ 15 units from UCSC" e)
      assertEqual "which" 1 (count "KRSG 80A · WRIT 2 · PHIL 9" e)
      assertBool "its count" ("8 left" `elem` texts e)
  , testCase "a row for every quarter, once, season over year" $ do
      e <- parsedPage page
      assertEqual "winters" 2 (count "Winter" e)
      assertEqual "springs" 2 (count "Spring" e)
      assertEqual "falls" 1 (count "Fall" e)
  , testCase "a class both readings share is drawn once" $ do
      e <- parsedPage page
      assertEqual "MATH 48C" 1 (count "MATH 48C" e)
      assertEqual "THTR 20A" 1 (count "THTR 20A" e)
      assertBool "units" ("4 units" `elem` texts e)
  , testCase "a class the scenario adds is a box in its lane, marked +" $ do
      e <- parsedPage page
      assertEqual "STAT" 1 (count "+ STAT C1000" e)
  , testCase "a class it drops is a box in its lane, marked −" $ do
      e <- parsedPage page
      assertEqual "ENGL C1000" 1 (count "− ENGL C1000" e)
      assertEqual "ENGL C1003" 1 (count "− ENGL C1003" e)
      assertEqual "ANTH 2A" 1 (count "− ANTH 2A" e)
  , testCase "a class both readings take is neither added nor dropped, even when the scenario takes it in another quarter" $ do
      e <- parsedPage page
      assertEqual "THTR 45A once" 1 (count "THTR 45A" e)
      assertEqual "not added" [] (filter (\t -> t `elem` ["+ THTR 45A", "+ THTR 1", "− THTR 45A", "− THTR 1"]) (texts e))
  , testCase "unnamed units are free electives, drawn like a class, and the scenario drops them too" $ do
      e <- parsedPage page
      assertEqual "electives: the box, and the sub-line of the dropped one" 2 (count "electives" e)
      assertEqual "dropped" 1 (count "− free" e)
  , testCase "a quarter that differs a great deal keeps to four boxes, the last counting the rest, and still reads" $ do
      let busy = accepting { rvSlices = (head (rvSlices accepting)) { scCourses = [("DDD 4", 4), ("EEE 5", 4), ("FFF 6", 4)] } : tail (rvSlices accepting) }
          crowd = asIs { rvSlices = (head (rvSlices asIs)) { scCourses = [("AAA 1", 4), ("BBB 2", 4), ("CCC 3", 4)] } : tail (rvSlices asIs) }
      e <- parsedPage (RoadPage crowd busy 12)
      assertEqual "counted, on two lines in the narrow box" ([1, 1]) [count "+3" e, count "more" e]
      fitsAndReads e
  , testCase "the requirements left after each quarter use the same bar and number in both lanes" $ do
      e <- parsedPage page
      assertBool "as is" (all (`elem` texts e) ["6 left", "4 left", "2 left", "0 left"])
      assertBool "if" (all (`elem` texts e) ["5 left", "2 left"])
  , testCase "where nothing changes but the count, only the count is drawn" $ do
      e <- parsedPage (RoadPage asIs asIs { rvOpen = [9, 7, 5, 3, 1, 0] } 12)
      assertEqual "added" [] (filter ("+ " `isPrefixOf`) (texts e))
      assertEqual "dropped" [] (filter ("− " `isPrefixOf`) (texts e))
      assertBool "counts" ("7 left" `elem` texts e)
  , testCase "nothing is drawn in the scenario lane where nothing differs" $ do
      e <- parsedPage (RoadPage asIs asIs 12)
      assertEqual "added" [] (filter ("+ " `isPrefixOf`) (texts e))
      assertEqual "dropped" [] (filter ("− " `isPrefixOf`) (texts e))
  , testCase "projected classes are dashed, planned ones solid" $ do
      e <- parsedPage page
      let dashed = length [() | r <- named "rect" e, attr "stroke-dasharray" r /= Nothing]
      assertBool "some dashed" (dashed > 0)
  , testCase "it ends at the degree; the scenario has its own degree box when the finish differs" $ do
      e <- parsedPage page
      assertEqual "as is" 1 (count "Degree · Spring 2028" e)
      assertEqual "if" 1 (count "Degree · Fall 2027" e)
  , testCase "when the finish is the same there is no second degree box" $ do
      e <- parsedPage (RoadPage asIs accepting { rvFinish = "Spring 2028" } 12)
      assertEqual "one degree" 1 (length (filter ("Degree · " `isPrefixOf`) (texts e)))
  , testCase "when it is not finished it ends with what is open, not a degree" $ do
      e <- parsedPage (RoadPage unfinished accepting 12)
      assertEqual "not done" 1 (count "Not done after Spring 2029" e)
      assertEqual "what is open" 1 (count "2 requirements open" e)
      assertEqual "no degree for it" 0 (count "Degree · Spring 2028" e)
  , testCase "a line joins a class to the one it unlocks, and nothing else is drawn as a line" $ do
      e <- parsedPage page
      assertEqual "one rung" 1 (length (named "line" e))
  , testCase "a line is drawn only to the next quarter, so none crosses a row of boxes" $ do
      e <- parsedPage (RoadPage asIs { rvLadder = [("ENGL C1000", "THTR 25")] } accepting 12)
      assertEqual "no rung" 0 (length (named "line" e))
  , testCase "the footnotes say that later quarters stand in for schedules not yet published" $ do
      e <- parsedPage page
      assertBool "stand-in" (any ("Later quarters assume" `isPrefixOf`) (texts e))
  , testCase "the fixture fits the page and reads at print size" $ do
      e <- parsedPage page
      fitsAndReads e
  , testCase "eight quarters fit: the rows tighten but never closer than 50 pt" $ do
      let eight r = r { rvSlices = [Slice (q ++ " " ++ y) [(c, 4), (c ++ "B", 4)] 0 (i > 1) | (i, (q, y), c) <- zip3 [0 :: Int ..] (take 8 (cycle [("Winter", "2027"), ("Spring", "2027"), ("Fall", "2027")])) ["AAA 1", "BBB 2", "CCC 3", "DDD 4", "EEE 5", "FFF 6", "GGG 7", "HHH 8"]]
                      , rvOpen = [16, 14 .. 0] , rvOpenSlots = [], rvFinish = "Spring 2029" }
      e <- parsedPage (RoadPage (eight asIs) (eight accepting) 12)
      fitsAndReads e
      let tops = rowTops e
          gaps = zipWith (-) (tail tops) tops
      assertEqual "rows" 10 (length tops)
      assertBool "not cramped" (all (>= 50) gaps)
  ] ++ map (private "the real page") realTests)

load :: Bool -> ProgramRef -> IO River
load accepting' prog = do
  w <- withCap 12 <$> (loadWorld foothillXml ucscXml =<< horizonTerms "../data")
  fromToday <$> (if accepting' then buildRiverAccepting else buildRiver) w "../data" prog

realTests :: [TestTree]
realTests =
  [ testCase ("the real " ++ prSlug prog ++ " page fits and reads at print size") $ do
      a <- load False prog
      b <- load True prog
      e <- parsedPage (RoadPage a b 12)
      fitsAndReads e
      assertBool "ends in a degree or in what is open" (any (\t -> "Degree · " `isInfixOf` t || "Not done " `isInfixOf` t) (texts e))
      assertBool "rows not cramped" (all (>= 50) (zipWith (-) (tail (rowTops e)) (rowTops e)))
  | prog <- [auditProgram, programRef "engineering"] ]
