{-# LANGUAGE OverloadedStrings #-}
module CatalogSpec (catalogTests) where

import Data.Aeson (eitherDecode, encode, object, (.=))
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (assertEqual, assertFailure, testCase)

import Ingest.Catalog
  ( Program (..), catalogIndex, declaredTotal, declaredUnits, isCode, pageRows, parseCatalog
  , programDocument, programLines, Line (..) )
import Requirements (Slot (..))

-- Catalog pages saved from catalog.foothill.edu (public course catalog, no student data).
fixture :: FilePath -> IO [Line]
fixture name = pageRows <$> readFile ("test/fixtures/catalog/" ++ name)

-- | The fixture's text alone, for the figures the page states in prose.
texts :: FilePath -> IO [String]
texts name = map lnText <$> fixture name

parsed :: FilePath -> IO ([Slot], Double, Int)
parsed name = do
  ls <- fixture name
  either (assertFailure . ("parseCatalog: " ++)) pure (parseCatalog ls)

-- | slot id -> (classes needed, codes).
shape :: [Slot] -> [(String, (Int, [String]))]
shape ss = [(slId s, (slCount s, slCodes s)) | s <- ss]

-- | Parse lines as the course table that follows a "Course List" caption. An indented line is one the
-- page printed inside a choice block; a flush one is not.
table :: [(Bool, String)] -> IO [Slot]
table ls = either (assertFailure . ("parseCatalog: " ++)) (\(ss, _, _) -> pure ss)
  (parseCatalog (Line "Course List" False : map (\(ind, t) -> Line t ind) ls))

-- | A flush line.
f :: String -> (Bool, String)
f t = (False, t)

-- | A line indented inside a choice block.
blockLine :: String -> (Bool, String)
blockLine t = (True, t)

-- Where a page came from and when: provenance the caller supplies, not the page.
engineeringUrl :: String
engineeringUrl = "https://catalog.foothill.edu/degrees-certificates/engineering/"

fetchedAt :: UTCTime
fetchedAt = UTCTime (fromGregorian 2026 11 27) (secondsToDiffTime (20 * 3600 + 25 * 60 + 31))

fetchedText :: String
fetchedText = "2026-11-27T20:25:31+00:00"

-- The Engineering page as `ingestCatalog` sees it: what it would write, without writing it.
engineeringProgram :: IO (Program, [Line])
engineeringProgram = do
  ls <- fixture "engineering.html"
  pg <- either (assertFailure . ("programDocument: " ++)) pure
          (programDocument "engineering" engineeringUrl fetchedAt ls)
  pure (pg, ls)

catalogTests :: TestTree
catalogTests = testGroup "catalog degree pages"
  [ testGroup "Film, Television, and Electronic Media AS-T (the Media degree)"
      [ testCase "the parse accounts for every unit the page declares" $ do
          ls <- texts media
          (_, units, blank) <- parsed media
          assertEqual "declared" (Just 29) (declaredTotal ls)
          assertEqual "declared text" "Major 29" (declaredUnits ls)
          assertEqual "parsed units" 29 units
          assertEqual "slots with no printed unit figure" 0 blank
      , testCase "three core courses, List A as one slot per area, and the List B/C choices, not seventeen requirements" $ do
          (ss, _, _) <- parsed media
          assertEqual "slots"
            [ ("comm5", (1, ["COMM 5"]))
            , ("mdia1", (1, ["MDIA 1", "MDIA 1H"]))
            , ("mdia52", (1, ["MDIA 52"]))
            , ("select-1-area-1", (1, ["MDIA 81B"]))
            , ("select-1-area-2", (1, ["MDIA 20"]))
            , ("select-2", (1, ["MDIA 2A", "MDIA 3"]))
            , ("select-3", (1, [ "HUMN 11", "HUMN 11H", "HUMN 12", "HUMN 12H", "HUMN 13"
                               , "MDIA 11", "MDIA 11H", "MDIA 12", "MDIA 12H", "MDIA 13"
                               , "MDIA 2B", "MDIA 2C", "MDIA 30", "MDIA 31", "MDIA 5"
                               , "MDIA 8A", "MDIA 8B" ]))
            ]
            (shape ss)
          assertEqual "no unit floors: every block counts courses" [] [slId s | s <- ss, slMinUnits s /= Nothing]
      , testCase "a choice block keeps the wording that introduced it, and an area its own heading" $ do
          (ss, _, _) <- parsed media
          assertEqual "labels"
            [ "Complete one course from each area of List A: Area 1: Audio"
            , "Complete one course from each area of List A: Area 2: Video or Film Production"
            , "And complete one course from List B:"
            , "And complete one course from List C:" ]
            [slLabel s | s <- ss, take 7 (slId s) == "select-"]
      ]
  , testGroup "Engineering AS (the page that was already ingested)"
      [ testCase "still eleven required courses and one 15-unit support block" $ do
          (ss, _, _) <- parsed engineering
          assertEqual "required slots" 11 (length [s | s <- ss, take 7 (slId s) /= "select-"])
          assertEqual "choice slots" [("select-1", 3)] [(slId s, slCount s) | s <- ss, take 7 (slId s) == "select-"]
          assertEqual "MATH 1A keeps its honours alternative" [["MATH 1A", "MATH 1AH"]] [slCodes s | s <- ss, slId s == "math1a"]
      , testCase "the 15-unit block keeps its 15 units as min_units, beside the class count the planner reads" $ do
          (ss, _, _) <- parsed engineering
          assertEqual "choice slots" [("select-1", 3, Just 15)] [(slId s, slCount s, slMinUnits s) | s <- ss, take 7 (slId s) == "select-"]
      , testCase "the parse accounts for every unit the page declares" $ do
          ls <- texts engineering
          (_, units, blank) <- parsed engineering
          assertEqual "declared" (Just 73) (declaredTotal ls)
          assertEqual "parsed units" 73 units
          assertEqual "slots with no printed unit figure" 0 blank
      ]
  , withResource engineeringProgram (const (pure ())) $ \res ->
      testGroup "the Engineering page as the document the file holds"
        [ testCase "the slots come from the page's last course table, not its suggested preparation one" $ do
            (pg, _) <- res
            let codes = concatMap slCodes (pgSlots pg)
            assertEqual "suggested preparation only" []
              [c | c <- ["MATH 48C", "MATH 47", "CHEM 25", "PHYS 2A", "PHYS 6"], c `elem` codes]
            assertEqual "core" ["CHEM 1A", "CHEM 1B", "ENGR 10"] (take 3 codes)
        , testCase "the document is the slug, its title, the caller's source and fetch time, and what the page yields" $ do
            (pg, _) <- res
            assertEqual "json"
              (encode (object
                [ "program" .= ("engineering" :: String), "title" .= ("engineering" :: String)
                , "source" .= engineeringUrl
                , "catalog_year" .= ("2026-2027" :: String)
                , "fetched" .= fetchedText, "declared_units" .= ("Major 73" :: String)
                , "parsed_units" .= (73 :: Double), "unit_check" .= pgCheck pg
                , "slots" .= pgSlots pg ]))
              (encode (pgDocument pg))
        , testCase "the unit check says the parse accounts for the declared total" $ do
            (pg, _) <- res
            assertEqual "check" "parsed units 73 = declared 73" (pgCheck pg)
        ]
  , testGroup "how a course table becomes slots"
      [ testCase "Common Course Numbering codes and their honours variants are courses" $ do
          assertEqual "isCode" [True, True, True, True, False, False]
            (map isCode ["ENGL C1000", "ECON C2002", "STAT C1000", "PSYC C1000H", "ENGL C", "ENGL CX100"])
          ss <- table [ f "ENGL C1000", f "ACADEMIC READING AND WRITING", f "5", f "or"
                      , f "ENGL C1000H", f "ACADEMIC READING AND WRITING - HONORS"
                      , f "STAT C1000", f "INTRODUCTION TO STATISTICS", f "5" ]
          assertEqual "slots" [("englc1000", (1, ["ENGL C1000", "ENGL C1000H"])), ("statc1000", (1, ["STAT C1000"]))] (shape ss)
      , testCase "a block counted in units records them exactly, a range by its lower bound" $ do
          ss <- table [ f "Select 16-18 units from the following:", f "16-18", blockLine "THTR 20B", blockLine "ACTING", blockLine "THTR 27", blockLine "STAGE COMBAT"
                      , f "Select 4.5 units from the following:", f "4.5", blockLine "MUS 1", blockLine "MUSIC", blockLine "MUS 2", blockLine "MUSIC AGAIN" ]
          assertEqual "count and min_units" [("select-1", 4, Just 16), ("select-2", 1, Just (9 / 2))]
            [(slId s, slCount s, slMinUnits s) | s <- ss]
      , testCase "a multi-course list range supplies both independent minima" $ do
          let html = "<table><caption>Course List</caption><tr><td colspan=\"2\"><span>Complete four courses from List A:</span></td><td class=\"hourscol\">16-18</td></tr><tr><td><div class=\"blockindent\">THTR 20B</div></td><td>ACTING II</td><td></td></tr><tr><td><div class=\"blockindent\">THTR 42</div></td><td>DESIGN</td><td></td></tr><tr><td>Total Units</td><td>28-32</td></tr></table>"
          ss <- either (assertFailure . show) (pure . (\(s, _, _) -> s)) (parseCatalog (pageRows html))
          assertEqual "explicit course and unit minima" [(4, Just 4, Just 16, ["THTR 20B", "THTR 42"])]
            [(slCount s, slMinCourses s, slMinUnits s, slCodes s) | s <- ss]
          assertEqual "both minima survive JSON" (Right ss) (eitherDecode (encode ss))
      , testCase "a min_units survives the JSON the file holds; a slot without one has no key" $ do
          let unitSlot = Slot "select-1" "Select 4.5 units from the following:" "major" 1 False ["MUS 1"] Nothing (Just (9 / 2)) Nothing
              plain = unitSlot { slMinUnits = Nothing }
          assertEqual "round trip" (Right [unitSlot, plain]) (eitherDecode (encode [unitSlot, plain]))
          assertEqual "no key" (encode (object
            [ "id" .= ("select-1" :: String), "label" .= slLabel plain, "group" .= ("major" :: String), "count" .= (1 :: Int)
            , "distinct_subjects" .= False, "codes" .= ["MUS 1" :: String] ])) (encode plain)
      , testCase "courses listed under area headings in an each-area block are one slot per area" $ do
          ss <- table [ f "Complete one course from each area of List B:", f "8-10"
                      , f "Area 1: Diversity", blockLine "Any course not used in List A", blockLine "ANTH 4", blockLine "FIRST PEOPLES", blockLine "ETHN 1", blockLine "ETHNIC STUDIES"
                      , f "Area 2", blockLine "GEOG 2", blockLine "HUMAN GEOGRAPHY", blockLine "or", blockLine "GEOG 10", blockLine "WORLD REGIONAL GEOGRAPHY" ]
          assertEqual "slots" [("select-1-area-1", (1, ["ANTH 4", "ETHN 1"])), ("select-1-area-2", (1, ["GEOG 10", "GEOG 2"]))] (shape ss)
      , testCase "an each-area block with a course outside any area stays one slot" $ do
          ss <- table [ f "Complete one course from each area of List A:", f "8"
                      , blockLine "MDIA 1", blockLine "FILM", f "Area 1: Audio", blockLine "MDIA 81B", blockLine "SOUND"
                      , f "Area 2: Video", blockLine "MDIA 20", blockLine "PRODUCTION" ]
          assertEqual "slots" [("select-1", (2, ["MDIA 1", "MDIA 20", "MDIA 81B"]))] (shape ss)
      , testCase "a flush course after a block is required again, with its own alternatives" $ do
          ss <- table [ f "Select two courses from the following:", f "10", blockLine "C S 1A", blockLine "JAVA", blockLine "C S 2A", blockLine "C++"
                      , f "MATH 1A", f "CALCULUS", f "5", f "or", f "MATH 1AH", f "HONORS CALCULUS I"
                      , f "PHYS 4A", f "GENERAL PHYSICS (CALCULUS)", f "6" ]
          assertEqual "slots"
            [("select-1", (2, ["C S 1A", "C S 2A"])), ("math1a", (1, ["MATH 1A", "MATH 1AH"])), ("phys4a", (1, ["PHYS 4A"]))]
            (shape ss)
      , testCase "a footnote figure inside a block is not a printed unit figure and does not end the block" $ do
          ss <- table [ f "Select eight units from the following:", f "8"
                      , blockLine "MTEC 49", blockLine "HISTORY OF MUSIC TECHNOLOGY", blockLine "1", blockLine "MTEC 51B", blockLine "STUDIO RECORDING II" ]
          assertEqual "slots" [("select-1", (2, ["MTEC 49", "MTEC 51B"]))] (shape ss)
      ]
  , testGroup "a program page that does not parse"
      [ testCase "no course table at all is an error, not an empty program" $
          assertEqual "error" (Left "no 'Course List' table on the page")
            (fmap pgCheck (programDocument "nope" engineeringUrl fetchedAt
              [Line "Degrees & Certificates" False, Line "Nothing here" False]))
      , testCase "a course table with no courses in it is an error too" $
          assertEqual "error" (Left "no course list found")
            (fmap pgCheck (programDocument "nope" engineeringUrl fetchedAt
              [Line "Course List" False, Line "Total Units" False]))
      ]
  , withResource (readFile "test/fixtures/catalog/index.html") (const (pure ())) $ \page ->
      testGroup "the index page, as (slug, title) pairs"
        [ testCase "every program on the trimmed page, sorted by slug, with the by-type links the page also offers" $ do
            html <- page
            assertEqual "pairs"
              [ ("aa", "Associate in Arts (AA) Degrees")
              , ("accounting", "Accounting")
              , ("anthropology", "Anthropology")
              , ("anthropology-aat", "Anthropology, AA-T")
              , ("apprenticeship-sheet-metal", "Apprenticeship - Sheet Metal")
              , ("art-history-aat", "Art History, AA-T")
              , ("artificial-intelligence", "Artificial Intelligence")
              , ("as", "Associate in Science (AS) Degrees")
              , ("by-type", "Degrees & Certificates by Type")
              , ("child-adolescent-development-aat", "Child and Adolescent Development, AA-T")
              , ("computer-science", "Computer Science")
              , ("computer-science-ast", "Computer Science, AS-T")
              , ("cte", "Career Technical Education (CTE) Degrees & Certificates")
              , ("engineering", "Engineering")
              , ("english", "English")
              , ("environmental-horticulture-design", "Environmental Horticulture and Design") ]
              (catalogIndex html)
        , testCase "nothing that is not a program page: no PDF, no requirements page, no site navigation" $ do
            html <- page
            let slugs = map fst (catalogIndex html)
            assertEqual "rejected" []
              [s | s <- ["degrees-certificates.pdf", "aa-as-requirements", "courses-az", "course-search"], s `elem` slugs]
        , testCase "printed as slug<TAB>title, which is what `ingest catalog --list` writes" $ do
            html <- page
            let ls = programLines (catalogIndex html)
            assertEqual "lines" 16 (length ls)
            assertEqual "first" "aa\tAssociate in Arts (AA) Degrees" (head ls)
            assertEqual "last" "environmental-horticulture-design\tEnvironmental Horticulture and Design" (last ls)
        ]
  , testGroup "which links on an index page count"
      [ testCase "a slug linked more than once keeps the first anchor's title; an anchor with no text is dropped" $
          assertEqual "pairs" [("art", "Art"), ("engineering", "Engineering")]
            (catalogIndex (concat
              [ "<ul>"
              , "<li><a href=\"/degrees-certificates/engineering/\">Engineering</a></li>"
              , "<li><a href=\"/degrees-certificates/art/\"></a></li>"
              , "<li><a href=\"/degrees-certificates/art/\">Art</a></li>"
              , "<li><a href=\"/degrees-certificates/art/\">Art, again</a></li>"
              , "</ul>" ]))
      , testCase "an absolute catalog URL is the same link as the path" $
          assertEqual "pairs" [("engineering", "Engineering")]
            (catalogIndex "<a href=\"https://catalog.foothill.edu/degrees-certificates/engineering/\">Engineering</a>")
      , testCase "a page with no program links on it yields nothing" $
          assertEqual "pairs" [] (catalogIndex "<html><body><a href=\"/about-us/\">About Us</a></body></html>")
      ]
  ]
  where
    media = "film-television-electronic-media-ast.html"
    engineering = "engineering.html"
