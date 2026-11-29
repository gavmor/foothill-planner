module TesSpec (tesTests) where

import TestPaths (privateDir, realCase)
import qualified Data.ByteString.Char8 as B8
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Ingest.Tes (parseCourses, parseTesMht)
import Requirements (Assumption (..), loadAssumptions)
import Tes

committed :: FilePath
committed = "../data/tes-ucsc.json"

-- A miniature of the page TES serves, saved as MHTML by the browser: header row with Begin/End columns,
-- one data row per equivalency, a cell that holds two courses, a fractional credit, and a begin date.
fixture :: B8.ByteString
fixture = B8.pack $ concat
  [ "From: <Saved by Blink>\r\n"
  , "Snapshot-Content-Location: https://example.test/tes?rid=1\r\n"
  , "Subject: TES Public View\r\n"
  , "Date: Fri, 27 Nov 2026 23:04:31 GMT\r\n"
  , "MIME-Version: 1.0\r\n"
  , "Content-Type: multipart/related;\r\n\ttype=\"text/html\";\r\n\tboundary=\"----B----\"\r\n\r\n\r\n"
  , "------B----\r\n"
  , "Content-Type: text/html\r\nContent-Transfer-Encoding: binary\r\nContent-Location: https://example.test/tes?rid=1\r\n\r\n"
  , "<html><body><table><tr><th>SENDING U</th><th>RECEIVING C</th><th>Note?</th><th>Begin</th><th>End</th></tr>"
  , row 1 "WRITING PROGRAM 2 RHETORIC AND INQUIRY (5)" "ENGL 1C ARGUMENTATIVE WRITING &amp; CRITICAL THINKING (5)" ""
  , row 2 "ECON 10A ECONOMICS OF ACCOUNTING (5)" "ACTG 1A FINANCIAL ACCOUNTING I (5) ACTG 1B FINANCIAL ACCOUNTING II (5)" "01/01/2017"
  , row 3 "ENVS 115A GIS APPLICATIONS (5) ENVS 115L GIS EXERCISES (2)" "GIST 12 INTRODUCTION TO GEOSPATIAL TECHNOLOGY (4)" ""
  , row 4 "CMPS 5J INTRODUCTION TO PROGRAMMING IN JAVA (5)" "C S 1A OBJECT-ORIENTED PROGRAMMING (4.5)" "01/01/2017"
  , "</table></body></html>\r\n"
  , "------B------\r\n" ]
  where
    row :: Int -> String -> String -> String -> String
    row n t f b = concat
      [ "<tr><td><a id=\"gdv_ctl", show n, "_btnViewCourseEQDetail\">", t, "</a></td>"
      , "<td><span id=\"gdv_ctl", show n, "_lblReceiveCourseCode\">", f, "</span></td>"
      , "<td> </td><td>", if null b then "&nbsp;" else b, "</td><td>&nbsp;</td><td><input type=\"checkbox\"></td></tr>" ]

course :: String -> String -> String -> Double -> TesCourse
course = TesCourse

tesTests :: TestTree
tesTests = testGroup "TES (Foothill transfer equivalencies, UCSC)"
  [ testGroup "parser, on a miniature saved page"
      [ testCase "header, provenance and row count" $ do
          t <- parsedFixture
          assertEqual "sending" "SENDING U" (tfSending t)
          assertEqual "receiving" "RECEIVING C" (tfReceiving t)
          assertEqual "url" "https://example.test/tes?rid=1" (tfSourceUrl t)
          assertEqual "saved" "Fri, 27 Nov 2026 23:04:31 GMT" (tfSaved t)
          assertEqual "rows" 4 (length (tfEquivalencies t))
      , testCase "a multi-word subject and an ampersand in a title" $ do
          t <- parsedFixture
          assertEqual "equivalency"
            [Equivalency [course "WRITING PROGRAM" "2" "RHETORIC AND INQUIRY" 5]
                         [course "ENGL" "1C" "ARGUMENTATIVE WRITING & CRITICAL THINKING" 5] Nothing Nothing]
            (lookupTransfer t "WRITING PROGRAM 2")
      , testCase "a cell with two courses is split, on either side" $ do
          t <- parsedFixture
          assertEqual "two Foothill courses" [("ACTG", "1A"), ("ACTG", "1B")]
            [(tcSubject c, tcNumber c) | e <- lookupTransfer t "ECON 10A", c <- eqFoothill e]
          assertEqual "two transfer courses" [("ENVS", "115A"), ("ENVS", "115L")]
            [(tcSubject c, tcNumber c) | e <- tfEquivalencies t, any ((== "GIST") . tcSubject) (eqFoothill e), c <- eqTransfer e]
      , testCase "fractional credits and ISO begin dates" $ do
          t <- parsedFixture
          assertEqual "credits" [4.5] [tcCredits c | e <- lookupTransfer t "CMPS 5J", c <- eqFoothill e]
          assertEqual "begin" [Just "2017-01-01"] (map eqBegin (lookupTransfer t "CMPS 5J"))
      , testCase "text after the last credits is an error, not silently dropped" $
          assertBool "rejected" (either (const True) (const False) (parseCourses "ENGL 1A COMPOSITION (5) STRAY"))
      ]
  , testGroup "committed data/tes-ucsc.json"
      [ testCase "23 UCSC rows" $ do
          c <- loadTes committed
          assertEqual "sending" "UNIVERSITY OF CALIFORNIA-SANTA CRUZ" (tfSending c)
          assertEqual "receiving" "FOOTHILL COLLEGE" (tfReceiving c)
          assertEqual "rows" 23 (length (tfEquivalencies c))
      , testCase "the rows behind the assumptions" $ do
          c <- loadTes committed
          let foothill key = [(tcSubject f, tcNumber f) | e <- lookupTransfer c key, f <- eqFoothill e]
          assertEqual "Kresge 80A" [("ENGL", "1A")] (foothill "KRESGE COLLEGE 80A")
          assertEqual "WRIT 2" [("ENGL", "1C")] (foothill "WRITING PROGRAM 2")
          assertEqual "PHIL 9" [("PHIL", "7")] (foothill "PHILOSOPHY 9")
      , realCase "every assumption names a TES row" $ do
          c <- loadTes committed
          as <- loadAssumptions (privateDir ++ "/ucsc-assumptions.toml")
          assertEqual "tes keys that resolve to nothing" [] [asUcsc a | a <- as, null (lookupTransfer c (asTes a))]
      , testCase "concise: a few header lines, then one line per equivalency" $ do
          n <- length . lines <$> readFile committed
          assertBool ("file has " ++ show n ++ " lines") (n <= 23 + 8)
      ]
  ]
  where
    parsedFixture = either (assertFailure . ("parseTesMht: " ++)) pure (parseTesMht fixture)
