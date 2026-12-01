-- | Where the tests find the private inputs (your two transcripts, your audit and its derived files, which are
-- not in this repository). Set PLANNER_PRIVATE to the directory holding them; `mise` does it for you.
-- Tests that need them are skipped, and say so, where the directory does not have them.
module TestPaths (foothillXml, ucscXml, privateDir, havePrivate, private, realCase, testData, programRef) where

import System.Directory (doesFileExist)
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, testCase)

import Programs (ProgramRef (..), resolvePrograms)

-- | The bundled data directory, relative to the package root the tests run in.
testData :: FilePath
testData = "../data"

-- | A programme as the data directory records it. Tests name a slug, never a major's display name:
-- the title is data, so a test that spelled one would be asserting the wrong thing.
programRef :: String -> ProgramRef
programRef slug = unsafePerformIO $ do
  r <- resolvePrograms testData [slug]
  either fail (\ps -> case ps of p : _ -> pure p; [] -> fail ("no program " ++ slug)) r
{-# NOINLINE programRef #-}

privateDir :: FilePath
privateDir = unsafePerformIO (maybe ".." id <$> lookupEnv "PLANNER_PRIVATE")
{-# NOINLINE privateDir #-}

foothillXml, ucscXml :: FilePath
foothillXml = privateDir ++ "/foothill.pesc.xml"
ucscXml = privateDir ++ "/ucsc.pesc.xml"

-- | Are the private inputs there?
havePrivate :: Bool
havePrivate = unsafePerformIO (and <$> mapM doesFileExist [foothillXml, ucscXml])
{-# NOINLINE havePrivate #-}

-- | A test or group that needs the private inputs: kept when they are there, otherwise an empty group whose
-- name says it was skipped.
private :: String -> TestTree -> TestTree
private name t
  | havePrivate = t
  | otherwise = testGroup (name ++ " (skipped: private inputs not found)") []

-- | A test case that needs the private inputs.
realCase :: String -> Assertion -> TestTree
realCase name = private name . testCase name
