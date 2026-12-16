-- | The quirks of a Degree Works worksheet copied out of a browser, each pinned on its own.
--
-- Every string in this file is invented. The shapes are real -- they were characterised from one
-- student's copy -- but no department, course number, title, grade, term, campus or heading from
-- that copy appears here, and the copy itself is in no repository. The vendor's own boilerplate
-- (status phrases, the column header, the grade-of-C sentence) is quoted on purpose: it is the same
-- in every audit and is what the parser matches on.
--
-- The quirks, in the order the module tackles them:
--
--  1. a course number may end in a period, which is a sentinel and not punctuation;
--  2. a course record arrives as one cell per line, under a column header with no row under it;
--  3. an alternation list shares one department across several numbers and may be cut off mid-list;
--  4. a heading is always printed twice, glued to its status phrase or repeated on the next line;
--  5. an area has sub-headings, and sentences about credits, which are neither courses nor noise;
--  6. the copy may stop anywhere, and what was read is still worth having.
module AuditWebSpec (auditWebTests) where

import Data.List (isInfixOf)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Ingest.Audit
  ( AuditReading (..), Printed (..), Row (..), SlotRule, anonymousDoc, header, loadSlotRules, parseRows
  , readAudit, reconcile, requirementSlots, slotRulesPath, transcriptDoc )
import Ingest.DegreeWorks
  ( WebBlock (..), WebCourse (..), WebDoc (..), WebLine (..), codesFrom, normNumber
  , readWebDoc, splitStatus, wcPartial, webLines )
import Ingest.Pesc (PescCourse (..), PescDoc (..), PescSession (..), buildPesc)
import Requirements (DegreeUnits (..), Slot (..))
import TestPaths (testData)
import Text.XML.Light (ppTopElement)
import Transcript (allCourses, parseTranscript)

rules :: IO [SlotRule]
rules = loadSlotRules (slotRulesPath testData)

-- | A worksheet copy of the general-education half of an audit: no programme section, three
-- sub-headings under one area, both ways of repeating a heading, a truncated alternation list, a
-- completed record and an in-progress one. It ends where the student stopped selecting.
geOnly :: String
geOnly = unlines
  [ "[Sample] All Courses must be completed with a Grade of 'C' or better"
  , ""
  , "ZZZZ 1 - SAMPLE EXPRESSION Not completeZZZZ 1 - SAMPLE EXPRESSION"
  , ""
  , "Major Requirements Not complete"
  , "Major Requirements"
  , ""
  , "Still needed:"
  , ""
  , "See ZZZZ 7 - SAMPLE PROGRAMME section"
  , ""
  , "Physical Sciences Not complete"
  , "Physical Sciences"
  , ""
  , "Still needed:"
  , ""
  , "1 Class in ZZZZ F099A or F099B or F42XY or YYYY F097. or F096. or F098..."
  , ""
  , "Science Laboratory Courses Not completeScience Laboratory Courses"
  , ""
  , "Still needed:"
  , ""
  , "1 Class in ZZZZ F095L or YYYY F097."
  , ""
  , "Biological Sciences Requirement is completeBiological Sciences"
  , ""
  , "Unmet conditions for this set of requirements:"
  , ""
  , "6-9 credits are required. You currently have 2, you still need 7 more credits."
  , ""
  , "Course\tTitle\tGrade\tUnits\tTerm\tRepeated"
  , ""
  , "QQQQ F088."
  , ""
  , "SAMPLE LIFE STUDY"
  , ""
  , "B+"
  , ""
  , "4"
  , ""
  , "2099 Fall Westvale"
  , ""
  , "Humanities When the in-progress classes are completed this requirement should be completeHumanities"
  , ""
  , "Course\tTitle\tGrade\tUnits\tTerm\tRepeated"
  , ""
  , "QQQQ F77QR"
  , ""
  , "SAMPLE SURVEY OF IDEAS"
  , ""
  , "IP"
  , ""
  , "(5)"
  , ""
  , "2100 Winter Westvale"
  ]

-- | The same copy, stopped in the middle of a record: the title is there, nothing after it is.
cutShort :: String
cutShort = init (unlines
  [ "Physical Sciences Not complete"
  , "Physical Sciences"
  , ""
  , "Still needed:"
  , ""
  , "1 Class in ZZZZ F099A"
  , ""
  , "Course\tTitle\tGrade\tUnits\tTerm\tRepeated"
  , ""
  , "QQQQ F088."
  , ""
  , "SAMPLE LIFE STUDY"
  ])

-- | A copy that does carry the programme's own section: the cross-reference points at a heading
-- that is in the text, so nothing about it is missing.
majorPresent :: String
majorPresent = unlines
  [ "Major Requirements"
  , ""
  , "Still needed:"
  , ""
  , "See ZZZZ 7 - SAMPLE PROGRAMME section"
  , ""
  , "ZZZZ 7 - SAMPLE PROGRAMME Not completeZZZZ 7 - SAMPLE PROGRAMME"
  , ""
  , "Sample Cluster Not completeSample Cluster"
  , ""
  , "Still needed:"
  , ""
  , "1 Class in QQQQ F088. or F098."
  ]

-- | A copy that began after the programme's section: it owes major units and never names the
-- section those units belong to.
shortfallOnly :: String
shortfallOnly = unlines
  [ "Major Units Not completeMajor Units"
  , ""
  , "Still needed:"
  , ""
  , "28 major units are required. You currently have 3, you still need 25 more units."
  , ""
  , "Physical Sciences Not completePhysical Sciences"
  , ""
  , "Still needed:"
  , ""
  , "1 Class in ZZZZ F099A"
  ]

reading :: String -> IO AuditReading
reading text = do
  rs <- rules
  pure (readAudit rs text)

missingSays :: AuditReading -> String -> Bool
missingSays r needle = any (needle `isInfixOf`) (arMissing r)

auditWebTests :: TestTree
auditWebTests = testGroup "a Degree Works worksheet copied out of a browser (invented copies)"
  [ testGroup "1. a course number may end in a period"
      [ testCase "the period is a sentinel for \"no letter suffix\", not the end of a sentence" $
          assertEqual "numbers" [Just "99", Just "99A", Just "42XY", Nothing]
            (map normNumber ["F099.", "F099A", "F42XY", "F099..."])
      , testCase "a period-suffixed number mid-list is read, and does not swallow the \"or\"" $
          assertEqual "codes" ["ZZZZ 99", "ZZZZ 98"] (codesFrom "ZZZZ F099. or F098.")
      , testCase "a line that is nothing but a period-suffixed code opens a record" $
          assertEqual "lines" [WCode "QQQQ" "88"] (webLines ["QQQQ F088."])
      ]

  , testGroup "2. a course record is one cell per line"
      [ testCase "the five cells become one row, with the campus dropped from the term" $ do
          let (rows, _) = parseRows geOnly
          assertEqual "rows"
            [ Row "Biological Sciences" "QQQQ" "88" "SAMPLE LIFE STUDY" "B+" 4 2099 "Fall"
            , Row "Humanities" "QQQQ" "77QR" "SAMPLE SURVEY OF IDEAS" "IP" 5 2100 "Winter" ]
            rows
      , testCase "parenthesised units are the in-progress marker and agree with the IP grade" $ do
          let (rows, _) = parseRows geOnly
          assertEqual "in-progress rows" [("IP", 5)] [(rwGrade r, rwUnits r) | r <- rows, rwGrade r == "IP"]
      , testCase "the column header is skipped, as one tabbed line or as one line per column" $ do
          assertEqual "tabbed" [WColumns] (webLines ["Course\tTitle\tGrade\tUnits\tTerm\tRepeated"])
          assertEqual "one per line" [WColumns] (webLines ["Course", "Title", "Grade", "Units", "Term"])
      , testCase "no row is invented for the header: the copy never puts one under it" $
          assertEqual "rows" ([], Printed [] Nothing Nothing)
            (parseRows (unlines ["Course\tTitle\tGrade\tUnits\tTerm\tRepeated", "", "Electives"]))
      ]

  , testGroup "3. an alternation list shares a department prefix"
      [ testCase "a bare number inherits the department, including a two-digit short form" $
          assertEqual "codes" ["ZZZZ 99A", "ZZZZ 99B", "ZZZZ 42XY", "YYYY 97"]
            (codesFrom "ZZZZ F099A or F099B or F42XY or YYYY F097.")
      , testCase "a number the copy cut off contributes nothing and stops nothing" $
          assertEqual "codes" ["ZZZZ 99A", "YYYY 97"] (codesFrom "ZZZZ F099A or YYYY F097. or F097...")
      , testCase "the list reaches the slot with the count the audit asked for" $ do
          ss <- slots geOnly
          assertEqual "codes" ["YYYY 96", "YYYY 97", "ZZZZ 42XY", "ZZZZ 99A", "ZZZZ 99B"]
            (concat [slCodes s | s <- ss, slId s == "5-phys"])
          assertEqual "count" [1] [slCount s | s <- ss, slId s == "5-phys"]
      , testCase "the next sub-heading's list starts a fresh department, not the last one seen" $ do
          ss <- slots geOnly
          assertEqual "codes" ["YYYY 97", "ZZZZ 95L"] (concat [slCodes s | s <- ss, slId s == "5-lab"])
      ]

  , testGroup "4. a heading is printed twice"
      [ testCase "glued to the status phrase with no separator at all" $
          assertEqual "split" (Just ("Sample Cluster", "Not complete", "Sample Cluster"))
            (splitStatus "Sample Cluster Not completeSample Cluster")
      , testCase "or alone on the next line" $
          assertEqual "lines" [WStatus "Sample Cluster" "Not complete"]
            (webLines ["Sample Cluster Not complete", "Sample Cluster"])
      , testCase "a status phrase with no heading before it is not a heading line" $
          assertEqual "split" Nothing (splitStatus "Not complete")
      , testCase "every heading in the copy yields exactly one block, whichever repeat it used" $
          assertEqual "headings"
            [ "ZZZZ 1 - SAMPLE EXPRESSION", "Major Requirements", "Physical Sciences"
            , "Science Laboratory Courses", "Biological Sciences", "Humanities" ]
            (map wbHeading (wdBlocks (readWebDoc geOnly)))
      , testCase "and the status phrase it carried is kept against it" $
          assertEqual "statuses"
            [ Just "Not complete", Just "Not complete", Just "Not complete", Just "Not complete"
            , Just "Requirement is complete"
            , Just "When the in-progress classes are completed this requirement should be complete" ]
            (map wbStatus (wdBlocks (readWebDoc geOnly)))
      ]

  , testGroup "5. sub-headings and condition sentences are neither courses nor noise"
      [ testCase "sub-headings inside an area are requirements in their own right" $ do
          ss <- slots geOnly
          assertEqual "slots" ["5-phys", "5-lab"] (map slId ss)
      , testCase "an \"Unmet conditions\" sentence is kept against its heading, not read as a course" $
          assertEqual "conditions"
            [("Biological Sciences", ["6-9 credits are required. You currently have 2, you still need 7 more credits."])]
            [ (wbHeading b, wbConditions b) | b <- wdBlocks (readWebDoc geOnly), not (null (wbConditions b)) ]
      , testCase "no condition sentence becomes a course or a course code" $ do
          r <- reading geOnly
          assertEqual "subjects" ["QQQQ", "QQQQ"] (map rwSubject (arCourses r))
      ]

  , testGroup "6. the copy may stop anywhere"
      [ testCase "a general-education-only copy parses, and says which section is not in it" $ do
          r <- reading geOnly
          assertEqual "slots" ["5-phys", "5-lab"] (map slId (arSlots r))
          assertBool ("expected a note about the programme's section, got " ++ show (arMissing r))
            (missingSays r ("the programme's own requirements are not in this text:"
                            ++ " it cross-references the section \"ZZZZ 7 - SAMPLE PROGRAMME\""))
      , testCase "a copy that begins after that section says so from the unit shortfall it owes" $ do
          r <- reading shortfallOnly
          assertEqual "slots" ["5-phys"] (map slId (arSlots r))
          assertBool ("expected a note about the shortfall, got " ++ show (arMissing r))
            (missingSays r "it states a major unit shortfall (28 major units are required.")
      , testCase "a copy that does carry that section says nothing of the sort" $ do
          r <- reading majorPresent
          assertBool ("unexpected note: " ++ show (arMissing r))
            (not (missingSays r "the programme's own requirements are not in this text"))
      , testCase "the old \"none listed any course codes\" failure is gone" $ do
          rs <- rules
          case requirementSlots rs geOnly of
            Left err -> assertFailure ("requirementSlots: " ++ err)
            Right ss -> assertBool ("expected slots, got " ++ show (map slId ss)) (not (null ss))
      , testCase "a list that ends in \"...\" is reported as truncated" $ do
          r <- reading geOnly
          assertBool ("expected a note about the list, got " ++ show (arMissing r))
            (missingSays r "truncated mid-list")
      , testCase "a record the copy cut short is kept as a partial, not dropped and not an error" $ do
          let doc = readWebDoc cutShort
          assertEqual "one record" 1 (length (wdCourses doc))
          assertEqual "what it got to" [("QQQQ", "88", "SAMPLE LIFE STUDY", "")]
            [(wcSubject c, wcNumber c, wcTitle c, wcGrade c) | c <- wdCourses doc]
          assertBool "it is partial" (all wcPartial (wdCourses doc))
      , testCase "the partial is counted in what is missing, and the requirement still reads" $ do
          r <- reading cutShort
          assertEqual "slots" ["5-phys"] (map slId (arSlots r))
          assertBool ("expected a note about the record, got " ++ show (arMissing r))
            (missingSays r "cut short by the end of the text")
      , testCase "only a text with no requirement and no course in it is a failure" $ do
          rs <- rules
          case requirementSlots rs "Sample Cluster Not complete\n\nnothing else at all\n" of
            Right ss -> assertFailure ("expected a failure, got " ++ show (map slId ss))
            Left err -> assertBool ("unexpected error: " ++ err) ("nothing to read" `isInfixOf` err)
      ]

  , testGroup "7. a figure the copy does not print is not a disagreement"
      [ testCase "a browser copy prints no unit total and no Area 1 GPA, and reconciles clean" $ do
          let (rows, printed) = parseRows geOnly
              (bad, _) = reconcile rows printed
          assertEqual "discrepancies" [] bad
      , testCase "it says instead that there was nothing to check those two against" $ do
          let (rows, printed) = parseRows geOnly
              (_, notes) = reconcile rows printed
          assertBool ("expected a note about the unit total, got " ++ show notes)
            (any ("this text prints no \"Units required / Units applied\" line, so the 0 units" `isInfixOf`) notes)
      , testCase "a printed total that really disagrees is still a discrepancy" $ do
          let text = geOnly ++ "\nUnits required: 90   Units applied: 77\n"
              (rows, printed) = parseRows text
              (bad, _) = reconcile rows printed
          assertEqual "discrepancies" ["total applied 0 % 1 /= printed \"77\""] bad
      , testCase "a class in progress is counted even when the copy stops before the In-progress block" $ do
          r <- reading (geOnly ++ "\nUnits required: 90   Units applied: 77\n")
          assertEqual "degree units" (Just (DegreeUnits 90 77 5)) (arDegree r)
      ]

  , testGroup "8. a copy with no header still yields a PESC document"
      [ testCase "no header is read from it, because there is no student id in the text" $
          assertBool "expected a refusal"
            (either (const True) (const False) (header geOnly))
      , testCase "the reading's document is the anonymous one, and says so" $ do
          r <- reading geOnly
          case transcriptDoc r of
            Left why -> assertFailure ("transcriptDoc: " ++ why)
            Right (doc, anonymous) -> do
              assertEqual "anonymous" True anonymous
              assertEqual "sessions" ["Fall 2099", "Winter 2100"] (map ssName (pdSessions doc))
      , testCase "anonymousDoc builds the same history with the identity fields empty" $ do
          let doc = anonymousDoc (fst (parseRows geOnly))
          assertEqual "person id" "" (pdPersonId doc)
          assertEqual "sessions" ["Fall 2099", "Winter 2100"] (map ssName (pdSessions doc))
          assertEqual "courses" [["QQQQ 88"], ["QQQQ 77QR"]]
            [[pcSubject c ++ " " ++ pcNumber c | c <- ssCourses s] | s <- pdSessions doc]
      , testCase "the planner's own transcript reader reads it back" $ do
          let xml = ppTopElement (buildPesc "2099-10-01T00:00:00-07:00" (anonymousDoc (fst (parseRows geOnly))))
          case parseTranscript xml of
            Left err -> assertFailure ("parseTranscript: " ++ err)
            Right tr -> assertEqual "courses" 2 (length (allCourses tr))
      ]
  ]
  where
    slots text = do
      rs <- rules
      either (assertFailure . ("requirementSlots: " ++)) pure (requirementSlots rs text)
