{-# LANGUAGE OverloadedStrings #-}
-- | A programme is data. No module may name one.
--
-- The guard derives its vocabulary from @DATA\/programs\/*.json@ -- the file names, the @program@ id
-- each file records and the @title@ it prints -- and fails if any of those words occurs anywhere
-- under a source root, comments included. Nothing in this module is a major's name: add a programme
-- file and the guard widens on its own; delete one and it narrows.
--
-- Scope is @src@ and @app@ of this package, plus the same two directories of the MCP repository when
-- it is checked out beside this one (or at @PLANNER_MCP@). Test code is deliberately out of scope: a
-- test may name a programme, because a test is where a programme's own behaviour is pinned.
module SlugGuardSpec (slugGuardTests, scanForSlugs, Violation (..), slugTokens, hasWord) where

import Control.Exception (bracket_)
import Control.Monad (filterM, forM)
import Data.Aeson (FromJSON (..), eitherDecodeFileStrict, withObject, (.:?))
import Data.Char (isAlphaNum, toLower)
import Data.List (isSuffixOf, nub, sort)
import System.Directory
  ( createDirectoryIfMissing, doesDirectoryExist, getTemporaryDirectory
  , listDirectory, removeDirectoryRecursive )
import System.Environment (lookupEnv)
import System.IO.Unsafe (unsafePerformIO)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

import Programs (auditSlug, programsDir)
import TestPaths (testData)

-- | One place a programme is named in source.
data Violation = Violation
  { vFile :: FilePath
  , vLine :: Int
  , vWord :: String
  , vText :: String
  } deriving (Eq, Show)

showViolation :: Violation -> String
showViolation v = vFile v ++ ":" ++ show (vLine v) ++ ": names the programme word \"" ++ vWord v
  ++ "\"\n      " ++ take 120 (dropWhile (== ' ') (vText v))

-- | What a programme file says about itself, beyond its file name.
data ProgramHead = ProgramHead (Maybe String) (Maybe String)

instance FromJSON ProgramHead where
  parseJSON = withObject "program" $ \o -> ProgramHead <$> o .:? "program" <*> o .:? "title"

-- | Degree vocabulary and ordinary English. A word here says what /kind/ of award a programme is, or
-- is a word any prose may use; it is not the name of one major, so source may contain it. Chosen by
-- meaning, not by what happens to pass: a word missing from this list is forbidden in source.
genericWords :: [String]
genericWords =
  [ "and", "for", "the", "with", "from", "into", "that", "this", "only", "other"
  , "general", "transfer", "degree", "studies", "option", "emphasis", "concentration"
  , "certificate", "associate", "bachelor", "program", "programme", "major", "minor"
  ]

-- | A word too short to be evidence: "ge", "ast", "aa", "as" collide with everything.
shortest :: Int
shortest = 4

-- | The words a programme is named by: the whole slug, the whole id, and every word of the slug, the
-- id and the title that is long enough and is not degree vocabulary.
slugTokens :: String -> Maybe String -> Maybe String -> [String]
slugTokens slug ident title = nub (phrases ++ filter keep (concatMap wordsOf phrases'))
  where
    low = map toLower
    phrases = low slug : [low i | Just i <- [ident], low i /= low slug]
    phrases' = phrases ++ [low t | Just t <- [title]]
    wordsOf = words . map (\c -> if isAlphaNum c then c else ' ')
    keep w = length w >= shortest && w `notElem` genericWords

-- | Every programme's vocabulary, from the data directory. The reserved audit slug is excluded: it
-- names no major (see 'Programs.auditSlug'), and it is spelled once, in source, by design.
forbiddenWords :: FilePath -> IO [String]
forbiddenWords dataDir = do
  let dir = programsDir dataDir
  there <- doesDirectoryExist dir
  if not there then pure [] else do
    names <- listDirectory dir
    let slugs = sort [take (length n - 5) n | n <- names, ".json" `isSuffixOf` n, n /= auditSlug ++ ".json"]
    tokens <- forM slugs $ \s -> do
      r <- eitherDecodeFileStrict (dir ++ "/" ++ s ++ ".json")
      let (ident, title) = case r of
            Right (ProgramHead i t) -> (i, t)
            Left _ -> (Nothing, Nothing)
      pure (slugTokens s ident title)
    pure (filter (/= map toLower auditSlug) (nub (concat tokens)))

-- | Is @needle@ in @haystack@ as a whole word? Letters, digits and @_@ are word characters, so
-- "starts" does not contain "arts" and @C_S@ is one word. Both sides are expected lower-case.
hasWord :: String -> String -> Bool
hasWord needle haystack = go True haystack
  where
    n = length needle
    wordChar c = isAlphaNum c || c == '_'
    go atStart s = case s of
      [] -> False
      (c : rest) ->
        let here = atStart && needle == take n s && not (any wordChar (take 1 (drop n s)))
        in here || go (not (wordChar c)) rest

-- | Source files under a root: everything, because a programme named in a comment, a cabal file or a
-- shell script is still a programme named in source. Build output and dot-directories are skipped.
sourceFiles :: FilePath -> IO [FilePath]
sourceFiles root = do
  isDir <- doesDirectoryExist root
  if not isDir then pure [] else do
    names <- listDirectory root
    let keep n = take 1 n /= "." && n /= "dist-newstyle"
    paths <- forM (sort (filter keep names)) $ \n -> do
      let p = root ++ "/" ++ n
      d <- doesDirectoryExist p
      if d then sourceFiles p else pure [p]
    pure (concat paths)

-- | Every place a forbidden word occurs under these roots.
scanForSlugs :: [String] -> [FilePath] -> IO [Violation]
scanForSlugs wordsForbidden roots = do
  files <- concat <$> mapM sourceFiles roots
  concat <$> mapM one files
  where
    one f = do
      src <- readFile f
      pure [ Violation f i w l
           | (i, l) <- zip [1 ..] (lines src)
           , w <- wordsForbidden
           , hasWord w (map toLower l) ]

-- | The MCP repository, when it is checked out where this one can see it.
mcpRoots :: IO [FilePath]
mcpRoots = do
  env <- lookupEnv "PLANNER_MCP"
  let candidates = maybe ["../../foothill-planner-mcp"] (: []) env
  here <- filterM doesDirectoryExist candidates
  case here of
    [] -> pure []
    repo : _ -> filterM doesDirectoryExist [repo ++ "/src", repo ++ "/app"]

tabulateRoots :: [FilePath]
tabulateRoots = ["src", "app"]

forbidden :: [String]
forbidden = unsafePerformIO (forbiddenWords testData)
{-# NOINLINE forbidden #-}

mcp :: [FilePath]
mcp = unsafePerformIO mcpRoots
{-# NOINLINE mcp #-}

-- | One real programme word, to prove the guard fires on it. Whichever one the data directory
-- happens to yield first: the test names no major either.
sampleWord :: String
sampleWord = case forbidden of
  w : _ -> w
  [] -> ""

-- | A scratch tree with the given files in it, scanned and thrown away.
withSourceTree :: String -> [(FilePath, String)] -> ([FilePath] -> IO a) -> IO a
withSourceTree name files act = do
  tmp <- getTemporaryDirectory
  let root = tmp ++ "/tabulate-slug-guard-" ++ name
  bracket_ (setup root) (removeDirectoryRecursive root) (act [root])
  where
    setup root = do
      stale <- doesDirectoryExist root
      if stale then removeDirectoryRecursive root else pure ()
      createDirectoryIfMissing True root
      mapM_ (\(n, body) -> writeFile (root ++ "/" ++ n) body) files

slugGuardTests :: TestTree
slugGuardTests = testGroup "no programme is named in source"
  [ testCase "there is a programme vocabulary to check against" $ do
      assertBool "no programme files under ../data/programs: the guard would pass vacuously"
        (not (null forbidden))
      assertBool ("the reserved audit slug must not be forbidden: " ++ show forbidden)
        (map toLower auditSlug `notElem` forbidden)
  , testCase "src and app name no programme" $ do
      vs <- scanForSlugs forbidden tabulateRoots
      assertEqual (unlines ("" : map showViolation vs)) [] (map vWord vs)
  , testCase "the MCP repository names no programme" $
      if null mcp
        then assertBool "skipped: no MCP checkout at ../../foothill-planner-mcp or $PLANNER_MCP" True
        else do
          vs <- scanForSlugs forbidden mcp
          assertEqual (unlines ("" : map showViolation vs)) [] (map vWord vs)
  , testCase "the guard catches a slug injected into a source file" $
      withSourceTree "injected" [("Hardcoded.hs", unlines
        [ "module Hardcoded (pick) where"
        , ""
        , "pick :: String -> Bool"
        , "pick s = s == " ++ show sampleWord
        ])] $ \roots -> do
          vs <- scanForSlugs forbidden roots
          assertBool ("expected a hit on line 4, got " ++ show vs)
            ((4, sampleWord) `elem` [(vLine v, vWord v) | v <- vs])
          assertEqual ("only line 4 names a programme, got " ++ show vs) [4] (nub (map vLine vs))
  , testCase "the guard catches a slug written only in a comment" $
      withSourceTree "comment" [("Commented.hs", unlines
        [ "-- | Handles the " ++ sampleWord ++ " case specially."
        , "module Commented () where"
        ])] $ \roots -> do
          vs <- scanForSlugs forbidden roots
          assertBool ("expected a hit on line 1, got " ++ show vs)
            ((1, sampleWord) `elem` [(vLine v, vWord v) | v <- vs])
          assertEqual ("only line 1 names a programme, got " ++ show vs) [1] (nub (map vLine vs))
  , testCase "the guard does not fire on a word that merely contains one" $
      withSourceTree "clean" [("Clean.hs", unlines
        [ "-- | Where the bar starts, and which parts of it are charted."
        , "module Clean (startsHere) where"
        , ""
        , "startsHere :: Int"
        , "startsHere = 1   -- the only one"
        ])] $ \roots -> do
          vs <- scanForSlugs forbidden roots
          assertEqual ("a substring must not count: " ++ show vs) [] vs
  , testCase "whole-word matching" $ do
      assertBool "arts in theatre-arts" (hasWord "arts" "theatre-arts")
      assertBool "arts at the end" (hasWord "arts" "the arts")
      assertBool "not inside starts" (not (hasWord "arts" "where it starts"))
      assertBool "not inside parts" (not (hasWord "arts" "the parts of it"))
      assertBool "a hyphenated slug is one needle" (hasWord "a-b-c" "the a-b-c programme")
      assertBool "not inside a longer identifier" (not (hasWord "plan" "planner"))
      assertBool "underscore is a word character" (not (hasWord "s" "c_s 1a"))
  , testCase "the vocabulary skips degree words and short words" $ do
      assertEqual "slug, slug words and title words" ["x-y-ast", "studio", "arts"]
        (slugTokens "x-y-ast" (Just "x-y-ast") (Just "Studio Arts for Transfer AA"))
      assertBool "\"arts\" is not degree vocabulary and stays forbidden"
        ("arts" `elem` slugTokens "studio-arts" Nothing Nothing)
      assertBool "\"only\" is ordinary English and is dropped"
        ("only" `notElem` slugTokens "undeclared-x-only" Nothing Nothing)
      assertBool "a three-letter award suffix is dropped"
        ("ast" `notElem` slugTokens "x-y-ast" Nothing Nothing)
  ]
