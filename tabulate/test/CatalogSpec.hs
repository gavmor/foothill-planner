{-# LANGUAGE OverloadedStrings #-}
module CatalogSpec (catalogTests) where

import Data.Aeson (encode, object, (.=))
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import System.Directory (doesFileExist)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Ingest.Catalog
  ( Program (..), UnitCheck (..), awardKind, awardTypes, catalogIndex, checkUnits, declaredTotal
  , declaredUnits, pageLines, parseCatalog, programAnchors, programDocument, programLines
  , unreadableDocument, unreadableReason )
import Programs (programsDir)
import Requirements (Slot (..))
import TestPaths (testData)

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
                , "award" .= ("AS" :: String), "awards" .= (["AS"] :: [String])
                , "source" .= engineeringUrl
                , "fetched" .= fetchedText, "readable" .= True
                , "declared_units" .= ("Major 73" :: String)
                , "parsed_units" .= (73 :: Double), "unit_check" .= pgCheck pg
                , "slots" .= pgSlots pg ]))
              (encode (pgDocument pg))
        , testCase "the unit check says the parse accounts for the declared total" $ do
            (pg, _) <- res
            assertEqual "check" "parsed units 73 = declared 73" (pgCheck pg)
            assertEqual "structured" (Accounted 73) (pgUnits pg)
            assertEqual "readable" Nothing (unreadableReason (pgUnits pg))
        ]
  , testGroup "a program page that does not parse"
      [ testCase "no course table at all is an error, not an empty program" $
          assertEqual "error" (Left "no 'Course List' table on the page")
            (fmap pgCheck (programDocument "nope" engineeringUrl fetchedAt ["Degrees & Certificates", "Nothing here"]))
      , testCase "a course table with no courses in it is an error too" $
          assertEqual "error" (Left "no course list found")
            (fmap pgCheck (programDocument "nope" engineeringUrl fetchedAt ["Course List", "Total Units"]))
      ]
  , testGroup "a parse the page's own unit total does not vouch for"
      [ testCase "short of the declared total: the programme is unreadable, and the reason says by how much" $
          assertEqual "reason"
            (Just "the parse accounts for 22 of the 35 units the page declares")
            (unreadableReason (checkUnits (Just 35) 22))
      , testCase "no declared total at all: unreadable, because there is nothing to check the parse against" $
          assertEqual "reason"
            (Just "the page declares no unit total, so the parse cannot be checked")
            (unreadableReason (checkUnits Nothing 288))
      , testCase "the totals agreeing is the only readable case" $
          assertEqual "reason" Nothing (unreadableReason (checkUnits (Just 29) 29))
      , testCase "an unreadable programme's file still records what it is and why it is flagged" $
          assertEqual "json"
            (encode (object
              [ "program" .= ("nope" :: String), "title" .= ("Nope, AA-T" :: String)
              , "award" .= ("AA-T" :: String), "awards" .= ([] :: [String])
              , "source" .= engineeringUrl, "fetched" .= fetchedText
              , "readable" .= False, "reason" .= ("no course list found" :: String)
              , "declared_units" .= ("?" :: String), "slots" .= ([] :: [Slot]) ]))
            (encode (unreadableDocument "nope" (Just "Nope, AA-T") engineeringUrl fetchedAt
                      ["Course List", "Total Units"] [] "no course list found"))
      ]
  , testGroup "what kind of award a page offers"
      [ testCase "the \"Award Type(s)\" block, as code and name" $
          assertEqual "pairs" [("AA", "Associate in Arts Degree"), ("CA", "Certificate of Achievement")]
            (awardTypes ["Award Type(s)", "Award Type(s)", "AA = Associate in Arts Degree", "CA = Certificate of Achievement", "Units Required"])
      , testCase "a page with no such block declares no award types" $
          assertEqual "pairs" [] (awardTypes ["Program Description", "Units Required", "Major: 29"])
      , testCase "a title's own suffix wins, which is how a transfer degree says what it is" $
          assertEqual "kind" "AS-T" (awardKind "Something, AS-T" ["Award Type(s)", "AA = Associate in Arts Degree"])
      , testCase "with no suffix the first award code on the page is the kind" $
          assertEqual "kind" "AA" (awardKind "Something" ["Award Type(s)", "AA = Associate in Arts Degree"])
      , testCase "a page that says neither says so" $
          assertEqual "kind" "?" (awardKind "Something" ["Program Description"])
      ]
  , withResource (readFile "test/fixtures/catalog/index.html") (const (pure ())) $ \page ->
      testGroup "the saved catalog index page"
        [ testCase "lists 122 programmes: the count the fixture declares, and what a refresh must come to" $ do
            html <- page
            assertEqual "programmes on the index" 122 (length (catalogIndex html))
        , testCase "the by-type landing pages the same page links in its prose are not programmes" $ do
            html <- page
            let slugs = map fst (catalogIndex html)
                anchored = map fst (programAnchors html)
            assertBool "the whole page links more than the sitemap lists" (length anchored > length slugs)
            assertEqual "every programme is still one of the page's own links" []
              [s | s <- slugs, s `notElem` anchored]
        , testCase "nothing that is not a program page: no PDF, no requirements page, no site navigation" $ do
            html <- page
            let slugs = map fst (catalogIndex html)
            assertEqual "rejected" []
              [s | s <- ["degrees-certificates.pdf", "aa-as-requirements", "courses-az", "course-search"], s `elem` slugs]
        , testCase "printed as slug<TAB>title, which is what `ingest catalog --list` writes" $ do
            html <- page
            let ls = programLines (catalogIndex html)
            assertEqual "lines" 122 (length ls)
            assertEqual "a line is the slug, a tab, and the title" 1
              (length (filter (== '\t') (head ls)))
        , testCase "every programme it lists has a file under data/programs, readable or flagged" $ do
            html <- page
            missing <- sequence
              [ do there <- doesFileExist (programsDir testData ++ "/" ++ s ++ ".json")
                   pure [s | not there]
              | (s, _) <- catalogIndex html ]
            assertEqual "programmes on the index with no file" [] (concat missing)
        ]
  , testGroup "which links on a page count as programmes"
      [ testCase "a slug linked more than once keeps the first anchor's title; an anchor with no text is dropped" $
          assertEqual "pairs" [("art", "Art"), ("engineering", "Engineering")]
            (programAnchors (concat
              [ "<ul>"
              , "<li><a href=\"/degrees-certificates/engineering/\">Engineering</a></li>"
              , "<li><a href=\"/degrees-certificates/art/\"></a></li>"
              , "<li><a href=\"/degrees-certificates/art/\">Art</a></li>"
              , "<li><a href=\"/degrees-certificates/art/\">Art, again</a></li>"
              , "</ul>" ]))
      , testCase "an absolute catalog URL is the same link as the path" $
          assertEqual "pairs" [("engineering", "Engineering")]
            (programAnchors "<a href=\"https://catalog.foothill.edu/degrees-certificates/engineering/\">Engineering</a>")
      , testCase "a page with no program links on it yields nothing" $
          assertEqual "pairs" [] (programAnchors "<html><body><a href=\"/about-us/\">About Us</a></body></html>")
      , testCase "where a page has an A-Z sitemap, only what the sitemap lists is a programme" $
          assertEqual "pairs" [("engineering", "Engineering")]
            (catalogIndex (concat
              [ "<p><a href=\"/degrees-certificates/by-type/\">Degrees &amp; Certificates by Type</a></p>"
              , "<div class=\"az_sitemap\"><div class=\"azMenu\">menu</div>"
              , "<ul><li><a href=\"/degrees-certificates/engineering/\">Engineering</a></li></ul>"
              , "</div>"
              , "<p><a href=\"/degrees-certificates/cte/\">Career Technical Education</a></p>" ]))
      , testCase "a page with no sitemap is read whole, so a hand-saved excerpt still lists its programmes" $
          assertEqual "pairs" [("engineering", "Engineering")]
            (catalogIndex "<a href=\"/degrees-certificates/engineering/\">Engineering</a>")
      ]
  ]
  where
    media = "film-television-electronic-media-ast.html"
    engineering = "engineering.html"
