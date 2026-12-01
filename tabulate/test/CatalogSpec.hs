{-# LANGUAGE OverloadedStrings #-}
module CatalogSpec (catalogTests) where

import Data.Aeson (encode, object, (.=))
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (assertEqual, assertFailure, testCase)

import Ingest.Catalog
  ( Program (..), catalogIndex, declaredTotal, declaredUnits, pageLines, parseCatalog
  , programDocument, programLines )
import Requirements (Slot (..))

-- Catalog pages saved from catalog.foothill.edu (public course catalog, no student data).
fixture :: FilePath -> IO [String]
fixture name = pageLines <$> readFile ("test/fixtures/catalog/" ++ name)

parsed :: FilePath -> IO ([Slot], Double, Int)
parsed name = do
  ls <- fixture name
  either (assertFailure . ("parseCatalog: " ++)) pure (parseCatalog ls)

-- | slot id -> (classes needed, codes).
shape :: [Slot] -> [(String, (Int, [String]))]
shape ss = [(slId s, (slCount s, slCodes s)) | s <- ss]

-- Where a page came from and when: provenance the caller supplies, not the page.
engineeringUrl :: String
engineeringUrl = "https://catalog.foothill.edu/degrees-certificates/engineering/"

fetchedAt :: UTCTime
fetchedAt = UTCTime (fromGregorian 2026 11 27) (secondsToDiffTime (20 * 3600 + 25 * 60 + 31))

fetchedText :: String
fetchedText = "2026-11-27T20:25:31+00:00"

-- The Engineering page as `ingestCatalog` sees it: what it would write, without writing it.
engineeringProgram :: IO (Program, [String])
engineeringProgram = do
  ls <- fixture "engineering.html"
  pg <- either (assertFailure . ("programDocument: " ++)) pure
          (programDocument "engineering" engineeringUrl fetchedAt ls)
  pure (pg, ls)

catalogTests :: TestTree
catalogTests = testGroup "catalog degree pages"
  [ testGroup "Film, Television, and Electronic Media AS-T (the Media degree)"
      [ testCase "the parse accounts for every unit the page declares" $ do
          ls <- fixture media
          (_, units, blank) <- parsed media
          assertEqual "declared" (Just 29) (declaredTotal ls)
          assertEqual "declared text" "Major 29" (declaredUnits ls)
          assertEqual "parsed units" 29 units
          assertEqual "slots with no printed unit figure" 0 blank
      , testCase "three core courses and the three List A/B/C choices, not seventeen requirements" $ do
          (ss, _, _) <- parsed media
          assertEqual "slots"
            [ ("comm5", (1, ["COMM 5"]))
            , ("mdia1", (1, ["MDIA 1", "MDIA 1H"]))
            , ("mdia52", (1, ["MDIA 52"]))
            , ("select-1", (2, ["MDIA 20", "MDIA 81B"]))
            , ("select-2", (1, ["MDIA 2A", "MDIA 3"]))
            , ("select-3", (1, [ "HUMN 11", "HUMN 11H", "HUMN 12", "HUMN 12H", "HUMN 13"
                               , "MDIA 11", "MDIA 11H", "MDIA 12", "MDIA 12H", "MDIA 13"
                               , "MDIA 2B", "MDIA 2C", "MDIA 30", "MDIA 31", "MDIA 5"
                               , "MDIA 8A", "MDIA 8B" ]))
            ]
            (shape ss)
      , testCase "a choice block keeps the wording that introduced it" $ do
          (ss, _, _) <- parsed media
          assertEqual "labels"
            [ "Complete one course from each area of List A:"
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
      , testCase "the parse accounts for every unit the page declares" $ do
          ls <- fixture engineering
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
                , "fetched" .= fetchedText, "declared_units" .= ("Major 73" :: String)
                , "parsed_units" .= (73 :: Double), "unit_check" .= pgCheck pg
                , "slots" .= pgSlots pg ]))
              (encode (pgDocument pg))
        , testCase "the unit check says the parse accounts for the declared total" $ do
            (pg, _) <- res
            assertEqual "check" "parsed units 73 = declared 73" (pgCheck pg)
        ]
  , testGroup "a program page that does not parse"
      [ testCase "no course table at all is an error, not an empty program" $
          assertEqual "error" (Left "no 'Course List' table on the page")
            (fmap pgCheck (programDocument "nope" engineeringUrl fetchedAt ["Degrees & Certificates", "Nothing here"]))
      , testCase "a course table with no courses in it is an error too" $
          assertEqual "error" (Left "no course list found")
            (fmap pgCheck (programDocument "nope" engineeringUrl fetchedAt ["Course List", "Total Units"]))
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
