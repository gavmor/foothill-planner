module BriefSvgSpec (briefSvgTests) where

import Data.List (isInfixOf, isPrefixOf)
import Data.Maybe (isJust, mapMaybe)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)
import Text.Read (readMaybe)
import Text.XML.Light

import Brief
import BriefSvg
import Route (RouteFloor (..))

math48c, engl, stat, englC1003 :: Card
math48c = Card "MATH 48C" "Precalculus III" 5 "TTh 1:30 - 3:45 PM" "30779" "12 of 40 seats open" "10 of 10 waitlist seats open" False
engl = Card "ENGL C1000" "Academic Reading and Writing" 5 "online" "31573" "3 of 30 seats open" "0 of 5 waitlist seats open" True
stat = Card "STAT C1000" "Introduction to Statistics" 5 "MW 9:00 - 11:15 AM" "32939" "20 of 35 seats open" "10 of 10 waitlist seats open" True
englC1003 = Card "ENGL C1003" "Critical Thinking and Writing" 5 "MW 10:00 - 12:15 PM" "31012" "13 of 30 seats open" "10 of 10 waitlist seats open" False

-- A Spring card that is completely open: seats are the same number twice.
open :: String -> Card
open i = Card i i 4 "online" "40001" "20 of 20 seats open" "10 of 10 waitlist seats open" False

chainEng :: [String]
chainEng = ["MATH 48C", "MATH 1A", "MATH 1B", "MATH 1C", "MATH 1D"]

brief :: Brief
brief = Brief
  { briefNow = [math48c]
  , briefWinter = [ProgramRow "Theatre AA-T" [engl] [stat], ProgramRow "Engineering AS" [engl] [englC1003]]
  , briefSpring = [ProgramRow "Theatre AA-T" [open "THTR 20A", open "ENGL C1003"] [open "THTR 45A", open "THTR 1"], ProgramRow "Engineering AS" [open "MATH 1A", open "ENGL C1003"] [open "CHEM 1A", open "MATH 1A"]]
  , briefRoutes =
      [ RouteRow "Theatre AA-T" (RouteFloor ["ENGL C1000", "ENGL C1001"] 2 (Just 5) 5 "Spring 2028") (RouteFloor ["ENGL C1001"] 1 Nothing 1 "Winter 2027") 49
      , RouteRow "Engineering AS" (RouteFloor chainEng 5 (Just 5) 5 "Spring 2028") (RouteFloor chainEng 5 Nothing 5 "Spring 2028") 49 ]
  , briefCap = 12
  }

parsedWith :: Brief -> IO Element
parsedWith b = maybe (assertFailure "not well-formed XML") pure (parseXMLDoc (renderBrief b))

parsed :: IO Element
parsed = parsedWith brief

-- Elements are namespaced once xmlns is declared, so match on the local name.
allElements :: Element -> [Element]
allElements e = e : concatMap allElements (elChildren e)

textElements :: Element -> [Element]
textElements e = [x | x <- allElements e, qName (elName x) == "text"]

texts :: Element -> [String]
texts = map strContent . textElements

attr :: String -> Element -> Maybe String
attr k = findAttr (unqual k)

briefSvgTests :: TestTree
briefSvgTests = testGroup "Brief SVG"
  [ testCase "is well-formed and a letter-sized portrait page" $ do
      e <- parsed
      assertEqual "viewBox" (Just "0 0 816 1056") (attr "viewBox" e)
  , testCase "leads with the action as a headline" $ do
      e <- parsed
      assertBool "headline" ("Register for MATH 48C now." `elem` texts e)
  , testCase "three numbered bands: today, the second class, the finish line" $ do
      e <- parsed
      let ts = texts e
      assertBool "band 1" (any ("LOCK THIS IN TODAY" `isInfixOf`) ts)
      assertBool "band 2" (any ("SECOND WINTER CLASS" `isInfixOf`) ts)
      assertBool "band 3" (any ("WHAT SETS YOUR FINISH LINE" `isInfixOf`) ts)
  , testCase "seats are a bar and a count, not a sentence to divide in your head" $ do
      e <- parsed
      let ts = texts e
      assertBool "hero" ("12 / 40 left" `elem` ts)
      assertBool "another course" ("3 / 30 left" `elem` ts)
      assertBool "stamped fresh" (any ("Nov 27" `isInfixOf`) ts)
  , testCase "the waitlist is a short tail, once per course, and says when it is closed" $ do
      e <- parsed
      let ts = texts e
      assertBool "open" ("+10 waitlist spots" `elem` ts)
      assertBool "full" ("waitlist full" `elem` ts)
  , testCase "a placement check is a pill, not a glyph in the course name" $ do
      e <- parsed
      let ts = texts e
      assertBool "pill" ("! Placement check" `elem` ts)
      assertBool "no flag glyph in course names" (not (any ('\9873' `elem`) ts))
  , testCase "the UCSC ruling is a gate with two branches" $ do
      e <- parsed
      let ts = texts e
      assertBool "gate" (any ("FOOTHILL'S UCSC RULING" `isInfixOf`) ts)
      assertBool "not accepted" (any ("IF NOT ACCEPTED" `isInfixOf`) ts)
      assertBool "accepted" (any ("IF ACCEPTED" `isInfixOf`) ts)
  , testCase "two programs with the same Winter class on today's audit share one card" $ do
      e <- parsed
      -- a card's course id is the 17 pt text; the same id also appears as a chip on the finish line
      let cardIds = [strContent t | t <- textElements e, attr "font-size" t == Just "17"]
      assertEqual "one ENGL C1000 card" 1 (length (filter (== "ENGL C1000") cardIds))
  , testCase "when the programs differ, each gets its own card" $ do
      e <- parsedWith brief { briefWinter = [ProgramRow "Theatre AA-T" [engl] [stat], ProgramRow "Engineering AS" [englC1003] [englC1003]] }
      let ts = texts e
      assertBool "both" (any ("ENGL C1000" `isPrefixOf`) ts && any ("ENGL C1003" `isPrefixOf`) ts)
  , testCase "only the courses you register for now carry a CRN: Winter, not Spring" $ do
      e <- parsed
      -- hero, the shared card, and one card per program on the UCSC branch
      assertEqual "CRN lines" 4 (length (filter ("CRN" `isInfixOf`) (texts e)))
  , testCase "Spring is a calm preview: one note when every section is open" $ do
      e <- parsed
      assertBool "note" (any ("100% open" `isInfixOf`) (texts e))
  , testCase "no such note when a Spring section is filling" $ do
      let filling = (open "THTR 20A") { cdSeats = "5 of 20 seats open" }
      e <- parsedWith brief { briefSpring = [ProgramRow "Theatre AA-T" [filling] [], ProgramRow "Engineering AS" [open "MATH 1A"] []] }
      assertBool "no note" (not (any ("100% open" `isInfixOf`) (texts e)))
  , testCase "what is assumed is drawn dashed" $ do
      e <- parsed
      assertBool "dashed" (any (isJust . attr "stroke-dasharray") (allElements e))
  , testCase "the finish line has a column per quarter and both programs' finish" $ do
      e <- parsed
      let ts = texts e
      mapM_ (\q -> assertBool q (q `elem` ts)) ["Winter 2027", "Spring 2027", "Fall 2027", "Winter 2028", "Spring 2028"]
      assertEqual "finish lines" 2 (length (filter (== "Earliest finish: Spring 2028") ts))
  , testCase "every chain course is a chip" $ do
      e <- parsed
      mapM_ (\c -> assertBool c (c `elem` texts e)) ["ENGL C1001", "MATH 1B", "MATH 1C", "MATH 1D"]
  , testCase "each program says what holds its finish: units for theatre, the chain for engineering" $ do
      e <- parsed
      let ts = texts e
      assertBool "theatre" (any ("Unit-bound" `isInfixOf`) ts)
      assertBool "engineering" (any (\t -> "Chain-locked" `isInfixOf` t && "UCSC" `isInfixOf` t) ts)
  , testCase "the caveats are on the page, once, small" $ do
      e <- parsed
      assertBool "offered every quarter" (any ("offered every quarter" `isInfixOf`) (texts e))
  , testCase "no text runs off the page, by an estimate of its width" $ do
      e <- parsed
      let overflow t = case (attr "x" t >>= readMaybe, attr "font-size" t >>= readMaybe) of
            (Just x, Just size) ->
              let w = fromIntegral (length (strContent t)) * size * 0.52 :: Double
                  (lo, hi) = case attr "text-anchor" t of
                    Just "end" -> (x - w, x)
                    Just "middle" -> (x - w / 2, x + w / 2)
                    _ -> (x, x + w)
              in lo < 0 || hi > 816
            _ -> False
      assertEqual "overflowing" [] [strContent t | t <- textElements e, overflow t]
  , testCase "nothing is placed outside the page" $ do
      e <- parsed
      let coords k = mapMaybe (\t -> attr k t >>= readMaybe) (textElements e) :: [Double]
      assertBool "there are text elements to check" (length (coords "x") > 40)
      assertBool "x in range" (all (\x -> x >= 0 && x <= 816) (coords "x"))
      assertBool "y in range" (all (\y -> y >= 0 && y <= 1056) (coords "y"))
  ]
