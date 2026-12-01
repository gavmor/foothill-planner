{-# LANGUAGE OverloadedStrings #-}
-- | Which programmes there are to plan for. A programme is a file, never a name in source:
-- everything under @DATA\/programs\/@ that @ingest catalog@ wrote, plus one reserved entry for the
-- major the student's own degree audit describes (which has no catalog file because it comes out of
-- the audit). Adding a major means adding a file here; it means no change to any module.
module Programs
  ( ProgramRef (..)
  , auditSlug
  , auditProgram
  , catalogPrograms
  , listPrograms
  , resolvePrograms
  , programsDir
  , prettySlug
  ) where

import Data.Aeson (FromJSON (..), eitherDecodeFileStrict, withObject, (.:?))
import Data.Char (isAlphaNum, toUpper)
import Data.List (isSuffixOf, sortOn)
import Data.Maybe (fromMaybe)
import System.Directory (doesDirectoryExist, listDirectory)

-- | A programme the planner can be pointed at: the slug it is named by and the title to print.
data ProgramRef = ProgramRef { prSlug :: String, prTitle :: String } deriving (Eq, Show)

-- | The one slug that is not a catalog file: the major the student's own audit still marks as
-- needed. Reserved, so a catalog programme can never shadow it, and spelled once.
auditSlug :: String
auditSlug = "audit"

-- | The reserved entry. Its title names no major: which major it is, is the audit's business.
auditProgram :: ProgramRef
auditProgram = ProgramRef auditSlug "The major in your own degree audit"

programsDir :: FilePath -> FilePath
programsDir dataDir = dataDir ++ "/programs"

-- | Just the title a program file records, if it records one.
newtype ProgramHead = ProgramHead (Maybe String)

instance FromJSON ProgramHead where
  parseJSON = withObject "program" $ \o -> ProgramHead <$> o .:? "title"

-- | A slug's hyphen-separated words, capitalised, with a word of three letters or fewer taken for an
-- acronym: @\"a-b-cde-fgh\"@ -> @\"A B CDE Fgh\"@. The fallback when a program file predates the
-- @title@ field. The example is deliberately not a real programme: no major is named in this module.
prettySlug :: String -> String
prettySlug = unwords . map word . words . map (\c -> if isAlphaNum c then c else ' ')
  where
    word w
      | length w <= 3 = map toUpper w
      | otherwise = case w of
          c : cs -> toUpper c : cs
          [] -> []

-- | Every catalog programme under a data directory, by slug.
catalogPrograms :: FilePath -> IO [ProgramRef]
catalogPrograms dataDir = do
  let dir = programsDir dataDir
  there <- doesDirectoryExist dir
  if not there then pure [] else do
    names <- listDirectory dir
    let slugs = sortOn id [take (length n - 5) n | n <- names, ".json" `isSuffixOf` n]
    mapM (\s -> ProgramRef s <$> titleOf dir s) slugs
  where
    titleOf dir s = do
      r <- eitherDecodeFileStrict (dir ++ "/" ++ s ++ ".json")
      pure $ case r of
        Right (ProgramHead t) -> fromMaybe (prettySlug s) t
        Left _ -> prettySlug s

-- | Everything that can be planned: the audit's own major first, then the catalog programmes.
listPrograms :: FilePath -> IO [ProgramRef]
listPrograms dataDir = (auditProgram :) <$> catalogPrograms dataDir

-- | The programmes named on a command line, in the order given; no names means all of them.
-- An unknown slug is an error naming what there was to choose from.
resolvePrograms :: FilePath -> [String] -> IO (Either String [ProgramRef])
resolvePrograms dataDir names = do
  known <- listPrograms dataDir
  pure $ case [n | n <- names, n `notElem` map prSlug known] of
    [] -> Right (if null names then known else [p | n <- names, p <- known, prSlug p == n])
    bad -> Left ("unknown program(s) " ++ unwords bad ++ "; known: " ++ unwords (map prSlug known))
