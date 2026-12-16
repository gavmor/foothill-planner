{-# LANGUAGE OverloadedStrings #-}
-- | A programme is data. No module may name one.
--
-- The guard derives its vocabulary from @DATA\/programs\/*.json@ -- the file names, the @program@ id
-- each file records and the @title@ it prints -- and fails if any of those /phrases/ occurs anywhere
-- under a source root, comments included. Nothing in this module is a major's name: add a programme
-- file and the guard widens on its own; delete one and it narrows.
--
-- Scope is @src@ and @app@ of this package, plus the same two directories of the MCP repository when
-- it is checked out beside this one (or at @PLANNER_MCP@). Test code is deliberately out of scope: a
-- test may name a programme, because a test is where a programme's own behaviour is pinned.
module SlugGuardSpec (slugGuardTests, scanForSlugs, Violation (..), slugTokens, hasWord, names) where

import Control.Exception (bracket_)
import Control.Monad (filterM, forM)
import Data.Aeson (FromJSON (..), eitherDecodeFileStrict, withObject, (.:?))
import Data.Char (isAlphaNum, isSpace, toLower)
import Data.List (isInfixOf, isSuffixOf, nub, sort)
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

-- | The phrases a programme is named by: its slug, the @program@ id its file records, the title it
-- prints, and that title without its award suffix (@\"X Y, AA-T\"@ -> @\"x y\"@, which is how a
-- display name is usually written).
--
-- Whole phrases, not their separate words. Against the whole catalog -- a hundred-odd programmes,
-- many with multi-word titles -- a word-level vocabulary is simply English: @\"language\"@,
-- @\"credit\"@, @\"work\"@, @\"level\"@, @\"development\"@ are all words of some programme's title,
-- and forbidding them would forbid writing ordinary prose. The claim the guard can keep making
-- honestly is the one that matters: no module names a programme by its slug, its id or its title.
slugTokens :: String -> Maybe String -> Maybe String -> [String]
slugTokens slug ident title = nub (filter keep (map low (slug : named)))
  where
    low = map toLower
    named = [i | Just i <- [ident]] ++ concat [[t, beforeLastComma t] | Just t <- [title]]
    beforeLastComma t = case break (== ',') (reverse t) of
      (_, _ : rest) -> reverse (dropWhile isSpace rest)
      _ -> t
    keep w = length w >= shortest && w `notElem` genericWords

-- | Every programme's vocabulary, from the data directory. The reserved audit slug is excluded: it
-- names no major (see 'Programs.auditSlug'), and it is spelled once, in source, by design.
forbiddenWords :: FilePath -> IO [String]
forbiddenWords dataDir = do
  let dir = programsDir dataDir
  there <- doesDirectoryExist dir
  if not there then pure [] else do
    files <- listDirectory dir
    let slugs = sort [take (length n - 5) n | n <- files, ".json" `isSuffixOf` n, n /= auditSlug ++ ".json"]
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

-- | Does a source line name this programme?
--
-- A name with a separator in it -- a hyphenated slug, a multi-word title -- is specific enough to be
-- evidence wherever it occurs, a comment included. A one-word name is not: every one-word programme
-- in the catalog is also an ordinary English word (@history@, @english@, @physics@), and source is
-- entitled to use the word. So a one-word name counts only where source uses it as a /value/: a
-- string literal that is exactly that name, which is how a hardcoded programme is always written --
-- @s == \"x\"@, @(\"x\", \"X Degree\")@, @pgSlug = \"x\"@.
names :: String -> String -> Bool
names needle line
  | separated needle = hasWord needle low
  | otherwise = ('"' : needle ++ "\"") `isInfixOf` low
  where
    low = map toLower line
    separated = any (\c -> c == '-' || c == ' ')

-- | Source files under a root: everything, because a programme named in a comment, a cabal file or a
-- shell script is still a programme named in source. Build output and dot-directories are skipped.
sourceFiles :: FilePath -> IO [FilePath]
sourceFiles root = do
  isDir <- doesDirectoryExist root
  if not isDir then pure [] else do
    entries <- listDirectory root
    let keep n = take 1 n /= "." && n /= "dist-newstyle"
    paths <- forM (sort (filter keep entries)) $ \n -> do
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
           , names w l ]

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

-- | One real programme name, to prove the guard fires on it: a separated one, so the injected-source
-- tests exercise the case that holds in a comment as well as in code. Whichever the data directory
-- happens to yield first: the test names no major either.
sampleWord :: String
sampleWord = case [w | w <- forbidden, any (\c -> c == '-' || c == ' ') w] of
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
  , testCase "a separated name is evidence anywhere; a one-word name only as a literal value" $ do
      assertBool "a hyphenated slug in a comment" (names "a-b-ast" "-- the a-b-ast case")
      assertBool "a multi-word title in a comment" (names "a b degree" "-- the A B Degree lane")
      assertBool "a one-word name as its own string literal"
        (names "basketry" "  pick s = s == \"basketry\"")
      assertBool "and in a pair of them" (names "basketry" "  [(\"basketry\", \"Basketry\")]")
      assertBool "but not as ordinary prose" (not (names "basketry" "-- read the basketry record"))
      assertBool "nor as an identifier" (not (names "basketry" "basketry :: Transcript -> [Slice]"))
      assertBool "nor inside a longer string"
        (not (names "basketry" "  capture \"AREA 1 - BASKETRY COMMUNICATION\""))
  , testCase "the vocabulary is whole names, and skips degree words and short ones" $ do
      assertEqual "slug, id, title, and the title without its award suffix"
        ["x-y-ast", "studio arts for transfer, aa", "studio arts for transfer"]
        (slugTokens "x-y-ast" (Just "x-y-ast") (Just "Studio Arts for Transfer, AA"))
      assertBool "a one-word title is a name in its own right"
        ("basketry" `elem` slugTokens "basketry" Nothing (Just "Basketry"))
      assertBool "a word of a multi-word title is not, because it is just English"
        ("arts" `notElem` slugTokens "x-y-ast" Nothing (Just "Studio Arts"))
      assertBool "\"only\" is ordinary English and is dropped"
        ("only" `notElem` slugTokens "only" Nothing Nothing)
      assertBool "a three-letter award suffix is too short to be evidence"
        ("ast" `notElem` slugTokens "ast" Nothing Nothing)
  ]
