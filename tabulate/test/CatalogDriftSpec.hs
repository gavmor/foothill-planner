-- | Exhaustiveness: the saved catalog index page against what the ingest wrote from it.
--
-- @CatalogSpec@ pins what "Ingest.Catalog" makes of the index page. This module asks the
-- separate question of whether the three things that have to agree still do: the page itself,
-- @data\/catalog-index.json@, and the files under @data\/programs@. A programme that falls out
-- of any one of them while the others keep it is drift, and the failure names it.
--
-- The page is read here a second time, by 'indexLinks', which knows nothing of
-- "Ingest.Catalog": it starts at the page's first A-Z letter heading and takes every link whose
-- href is exactly @\/degrees-certificates\/\<slug\>\/@. The production reader scopes itself to
-- the @az_sitemap@ division instead. Two rules that have to come to the same answer on the same
-- page is the point — a page change that defeats one of them is then a failure rather than a
-- quietly shorter list.
module CatalogDriftSpec (catalogDriftTests, indexLinks) where

import Data.Aeson (Value (..))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.Char (isDigit, isLower)
import Data.List (isPrefixOf, nub, sort, stripPrefix)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import System.Directory (doesFileExist)
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Ingest.Catalog (catalogIndex)
import Programs (programsDir)
import TestPaths (testData)

indexPage :: FilePath
indexPage = "test/fixtures/catalog/index.html"

indexFile :: FilePath
indexFile = testData ++ "/catalog-index.json"

-- | One programme as @data/catalog-index.json@ records it.
data Recorded = Recorded
  { rcSlug     :: String
  , rcTitle    :: String
  , rcReadable :: Bool
  } deriving (Eq, Show)

-- | Everything the three sources say, read once for the whole group.
data Sources = Sources
  { srPage     :: [(String, String)]   -- ^ the page, read by 'indexLinks'
  , srParsed   :: [(String, String)]   -- ^ the page, read by "Ingest.Catalog"
  , srRecorded :: [Recorded]           -- ^ data/catalog-index.json
  , srDeclared :: Int                  -- ^ its own programs_listed
  }

load :: IO Sources
load = do
  html <- readFile indexPage
  (entries, declared) <- readRecorded indexFile
  pure (Sources (indexLinks html) (catalogIndex html) entries declared)

catalogDriftTests :: TestTree
catalogDriftTests = withResource load (const (pure ())) $ \res ->
  testGroup "the catalog index against what was ingested from it"
    [ testCase "reading the saved page a second way finds the same programmes" $ do
        s <- res
        assertBool "the independent reading found nothing: the page or the rule changed"
          (not (null (srPage s)))
        assertEqual "programmes the independent reading finds on the page" 122 (length (srPage s))
        assertEqual "slugs this module reads that Ingest.Catalog does not" []
          [slug | (slug, _) <- srPage s, slug `notElem` map fst (srParsed s)]
        assertEqual "slugs Ingest.Catalog reads that this module does not" []
          [slug | (slug, _) <- srParsed s, slug `notElem` map fst (srPage s)]
        assertEqual "the two readings disagree about a title" []
          [ (slug, mine, theirs)
          | (slug, mine) <- srPage s, Just theirs <- [lookup slug (srParsed s)], mine /= theirs ]
    , testCase "a title comes out as text: no markup, no entity left undecoded" $ do
        s <- res
        assertEqual "titles with markup in them" [] [t | (_, t) <- srPage s, '<' `elem` t]
        assertEqual "titles with an entity left in them" [] [t | (_, t) <- srPage s, undecoded t]
    , testCase "no programme is listed twice on the page" $ do
        s <- res
        let slugs = map fst (srPage s)
        assertEqual "duplicated slugs" [] (duplicates slugs)
    , testCase "the page and data/catalog-index.json list the same programmes" $ do
        s <- res
        let onPage = sort (map fst (srPage s))
            inFile = sort (map rcSlug (srRecorded s))
        assertEqual (describe "on the page but not in catalog-index.json" (srPage s)
                      [slug | slug <- onPage, slug `notElem` inFile])
          [] [slug | slug <- onPage, slug `notElem` inFile]
        assertEqual "in catalog-index.json but not on the page" []
          [slug | slug <- inFile, slug `notElem` onPage]
        assertEqual "programs_listed against the page" (length onPage) (srDeclared s)
    , testCase "the title the page prints is the title catalog-index.json recorded" $ do
        s <- res
        assertEqual "(slug, on the page, in catalog-index.json)" []
          [ (rcSlug r, pageTitle', rcTitle r)
          | r <- srRecorded s
          , Just pageTitle' <- [lookup (rcSlug r) (srPage s)]
          , pageTitle' /= rcTitle r ]
    , testCase "every programme on the page has a file under data/programs" $ do
        s <- res
        missing <- filterMissing [slug | (slug, _) <- srPage s]
        assertEqual (describe "on the page with no file under data/programs" (srPage s) missing)
          [] missing
    , testCase "each programme's own file agrees with the index about whether it could be read" $ do
        s <- res
        disagreed <- sequence
          [ do flag <- fileReadable (rcSlug r)
               pure [(rcSlug r, rcReadable r, flag) | flag /= Just (rcReadable r)]
          | r <- srRecorded s ]
        assertEqual "index says (slug, index readable, file readable)" [] (concat disagreed)
    , testCase "catalog-index.json's readable and unreadable totals are the entries it holds" $ do
        s <- res
        counts <- readCounts indexFile
        assertEqual "readable" (length [r | r <- srRecorded s, rcReadable r]) (fst counts)
        assertEqual "unreadable" (length [r | r <- srRecorded s, not (rcReadable r)]) (snd counts)
        assertEqual "programs_listed" (length (srRecorded s)) (srDeclared s)
    ]

-- | Slugs and titles for the ones that drifted, so a failure says which programmes they are.
describe :: String -> [(String, String)] -> [String] -> String
describe what page slugs =
  what ++ " (" ++ show (length slugs) ++ "):\n"
    ++ unlines ["  " ++ slug ++ "\t" ++ fromMaybe "" (lookup slug page) | slug <- slugs]

filterMissing :: [String] -> IO [String]
filterMissing slugs = fmap concat . sequence $
  [ do there <- doesFileExist (programsDir testData ++ "/" ++ slug ++ ".json")
       pure [slug | not there]
  | slug <- slugs ]

duplicates :: [String] -> [String]
duplicates xs = nub [x | (x, n) <- counted, n > (1 :: Int)]
  where counted = [(x, length (filter (== x) xs)) | x <- nub xs]

-- ---------------------------------------------------------------------------
-- The index page, read without Ingest.Catalog
-- ---------------------------------------------------------------------------

-- | (slug, title) for every programme the saved index page lists, first link per slug.
indexLinks :: String -> [(String, String)]
indexLinks = dedupe . collect . azListing

-- | The A-Z listing: everything from the page's first letter heading on. The by-type landing
-- pages the same page links from its prose come before that heading, which is what keeps them
-- out without naming any of them.
azListing :: String -> String
azListing page = snd (breakOn "letternav-head" page)

collect :: String -> [(String, String)]
collect s = case breakOn href s of
  (_, "") -> []
  (_, rest) ->
    let (value, afterValue) = break (== '"') (drop (length href) rest)
    in case (programSlug value, anchorText afterValue) of
         (Just slug, Just (title, remainder)) -> (slug, title) : collect remainder
         _ -> collect afterValue
  where href = "href=\""

-- | The text of the anchor whose attributes start here, and what follows it.
anchorText :: String -> Maybe (String, String)
anchorText s = case break (== '>') s of
  (_, "") -> Nothing
  (_, _ : afterTag) -> case breakOn "</a>" afterTag of
    (_, "") -> Nothing
    (text, rest) -> Just (normalise (unescape text), drop 4 rest)

-- | @\/degrees-certificates\/engineering\/@ -> @engineering@; anything else is not a programme
-- page, which is how the PDF download link and the site's navigation stay out.
programSlug :: String -> Maybe String
programSlug value = case stripPrefix "/degrees-certificates/" (dropOrigin value) of
  Just rest -> case break (== '/') rest of
    (slug, "/") | not (null slug), all slugChar slug -> Just slug
    _ -> Nothing
  Nothing -> Nothing
  where
    slugChar c = isLower c || isDigit c || c == '-'
    dropOrigin v = fromMaybe v (stripPrefix "https://catalog.foothill.edu" v)

dedupe :: [(String, String)] -> [(String, String)]
dedupe = go []
  where
    go _ [] = []
    go seen ((slug, title) : rest)
      | null title || slug `elem` seen = go seen rest
      | otherwise = (slug, title) : go (slug : seen) rest

breakOn :: String -> String -> (String, String)
breakOn needle = go ""
  where
    go acc s
      | needle `isPrefixOf` s = (reverse acc, s)
      | otherwise = case s of
          []     -> (reverse acc, "")
          c : cs -> go (c : acc) cs

normalise :: String -> String
normalise = unwords . words

unescape :: String -> String
unescape [] = []
unescape ('&' : cs) = case break (== ';') cs of
  (name, ';' : rest) | Just c <- lookup name entities -> c ++ unescape rest
  _ -> '&' : unescape cs
unescape (c : cs) = c : unescape cs

entities :: [(String, String)]
entities =
  [ ("amp", "&"), ("lt", "<"), ("gt", ">"), ("quot", "\""), ("apos", "'")
  , ("#39", "'"), ("#x27", "'"), ("nbsp", " ") ]

-- | An entity reference the decoder did not know, which would be a title with @&rsquo;@ in it.
undecoded :: String -> Bool
undecoded t = case breakOn "&" t of
  (_, "") -> False
  (_, _ : rest) -> case break (== ';') rest of
    (name, ';' : _) | not (null name), all isEntityChar name -> True
    _ -> False
  where isEntityChar c = isLower c || isDigit c || c == '#' || c == 'x'

-- ---------------------------------------------------------------------------
-- data/catalog-index.json, read without Programs
-- ---------------------------------------------------------------------------

readRecorded :: FilePath -> IO ([Recorded], Int)
readRecorded path = do
  o <- readObject path
  entries <- case KM.lookup (Key.fromString "programs") o of
    Just (Array xs) -> mapM recorded (foldr (:) [] xs)
    _ -> assertFailure (path ++ " has no 'programs' array")
  declared <- case KM.lookup (Key.fromString "programs_listed") o of
    Just (Number n) -> pure (round n)
    _ -> assertFailure (path ++ " does not declare 'programs_listed'")
  pure (entries, declared)

readCounts :: FilePath -> IO (Int, Int)
readCounts path = do
  o <- readObject path
  let count k = case KM.lookup (Key.fromString k) o of
        Just (Number n) -> round n
        _ -> -1
  pure (count "readable", count "unreadable")

recorded :: Value -> IO Recorded
recorded v@(Object e) = case KM.lookup (Key.fromString "program") e of
  Just (String slug) -> pure Recorded
    { rcSlug = T.unpack slug
    , rcTitle = maybe "" T.unpack (stringAt "title")
    , rcReadable = KM.lookup (Key.fromString "readable") e /= Just (Bool False)
    }
  _ -> assertFailure ("a catalog-index entry has no 'program': " ++ show v)
  where
    stringAt k = case KM.lookup (Key.fromString k) e of
      Just (String t) -> Just t
      _ -> Nothing
recorded v = assertFailure ("a catalog-index entry is not an object: " ++ show v)

-- | The @readable@ flag a programme's own file carries, or 'Nothing' where there is no file.
fileReadable :: String -> IO (Maybe Bool)
fileReadable slug = do
  let path = programsDir testData ++ "/" ++ slug ++ ".json"
  there <- doesFileExist path
  if not there
    then pure Nothing
    else do
      decoded <- Aeson.eitherDecodeFileStrict path
      pure $ case decoded of
        Right (Object o) -> case KM.lookup (Key.fromString "readable") o of
          Just (Bool b) -> Just b
          _             -> Just True   -- a file that does not say is taken at its word
        _ -> Nothing

readObject :: FilePath -> IO (KM.KeyMap Value)
readObject path = do
  decoded <- Aeson.eitherDecodeFileStrict path
  case decoded of
    Right (Object o) -> pure o
    Right _          -> assertFailure (path ++ " is not a JSON object")
    Left err         -> assertFailure (path ++ ": " ++ err)
