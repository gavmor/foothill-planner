{-# LANGUAGE OverloadedStrings #-}
module CatalogSpec (catalogTests) where

import Data.Aeson (Value, encode, object, (.=))
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (assertEqual, assertFailure, testCase)

import Ingest.Catalog (catalogIndex, declaredUnits, pageLines, programDocument, programLines)
import Requirements (Slot (..))

-- Trimmed copies of two real catalog pages, saved so the parsers can be tested without the network:
-- the A-Z index of degrees and certificates, and the Engineering program page.
indexHtml, engineeringHtml :: FilePath
indexHtml = "test/fixtures/catalog/index.html"
engineeringHtml = "test/fixtures/catalog/engineering.html"

-- Where the Engineering page came from and when: provenance the caller supplies, not the page.
source :: String
source = "https://catalog.foothill.edu/degrees-certificates/engineering/"

fetchedAt :: UTCTime
fetchedAt = UTCTime (fromGregorian 2026 11 27) (secondsToDiffTime (20 * 3600 + 25 * 60 + 31))

fetchedText :: String
fetchedText = "2026-11-27T20:25:31+00:00"

-- The Engineering page as `ingestCatalog` sees it: the document it would write, and the slots in it.
engineering :: IO (Either String (Value, [Slot]), [String])
engineering = do
  ls <- pageLines <$> readFile engineeringHtml
  pure (programDocument "engineering" source fetchedAt ls, ls)

catalogTests :: TestTree
catalogTests = testGroup "catalog"
  [ withResource (readFile indexHtml) (const (pure ())) $ \page -> testGroup "the index page, as (slug, title) pairs"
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
  , withResource engineering (const (pure ())) $ \res -> testGroup "a program page, as the document the file holds"
      [ testCase "the Engineering page's slots come from its last course table, not its suggested preparation one" $ do
          sl <- slotsOf res
          assertEqual "ids" ["chem1a", "math1a", "phys4a", "select-1"] (map slId sl)
          assertEqual "codes"
            [["CHEM 1A"], ["MATH 1A", "MATH 1AH"], ["PHYS 4A"], ["BIOL 28", "C S 1A", "ENGR 28", "MATH 2B"]]
            (map slCodes sl)
          -- "Select 15 units" is three classes at the five units a class is assumed to carry.
          assertEqual "counts" [1, 1, 1, 3] (map slCount sl)
      , testCase "the document is the slug, the caller's source and fetch time, the page's unit total and the slots" $ do
          (doc, sl) <- either assertFailure pure . fst =<< res
          assertEqual "json"
            (encode (object
              [ "program" .= ("engineering" :: String), "source" .= source
              , "fetched" .= fetchedText, "declared_units" .= ("Major 73" :: String), "slots" .= sl ]))
            (encode doc)
      , testCase "declaredUnits reads the page's own \"Major: 73\"" $ do
          (_, ls) <- res
          assertEqual "units" "Major 73" (declaredUnits ls)
      ]
  , testGroup "a program page that does not parse"
      [ testCase "no course table at all is an error, not an empty program" $
          assertEqual "error" (Left "no 'Course List' table on the page")
            (fmap snd (programDocument "nope" source fetchedAt ["Degrees & Certificates", "Nothing here"]))
      , testCase "a course table with no courses in it is an error too" $
          assertEqual "error" (Left "no course list found")
            (fmap snd (programDocument "nope" source fetchedAt ["Course List", "Total Units"]))
      ]
  ]
  where
    slotsOf res = snd <$> (either assertFailure pure . fst =<< res)
