module CatalogSpec (catalogTests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertEqual, assertFailure, testCase)

import Ingest.Catalog (declaredTotal, declaredUnits, pageLines, parseCatalog)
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
  ]
  where
    media = "film-television-electronic-media-ast.html"
    engineering = "engineering.html"
