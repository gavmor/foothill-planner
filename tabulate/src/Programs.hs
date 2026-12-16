{-# LANGUAGE OverloadedStrings #-}
-- | Which programmes there are to plan for. A programme is a file, never a name in source:
-- everything under @DATA\/programs\/@ that @ingest catalog@ wrote, plus one reserved entry for the
-- major the student's own degree audit describes (which has no catalog file because it comes out of
-- the audit). Adding a major means adding a file here; it means no change to any module.
module Programs
  ( ProgramRef (..)
  , Readable (..)
  , isReadable
  , auditSlug
  , auditProgram
  , catalogPrograms
  , readablePrograms
  , listPrograms
  , resolvePrograms
  , programsDir
  , prettySlug
  ) where

import Data.Aeson (FromJSON (..), eitherDecodeFileStrict, withObject, (.!=), (.:?))
import Data.Char (isAlphaNum, toUpper)
import Data.List (isSuffixOf, sortOn)
import Data.Maybe (fromMaybe)
import System.Directory (doesDirectoryExist, listDirectory)

-- | Whether the catalog page behind a programme parsed into requirements that its own declared unit
-- total vouches for -- and, when it did not, why not. A programme is listed either way: the catalog
-- says it exists, so it is in the list whether or not this repository can yet read it.
data Readable = Readable | Unreadable String deriving (Eq, Show)

isReadable :: ProgramRef -> Bool
isReadable p = prState p == Readable

-- | A programme the planner can be pointed at: the slug it is named by, the title to print, and
-- whether its requirements are there to plan from.
data ProgramRef = ProgramRef { prSlug :: String, prTitle :: String, prState :: Readable } deriving (Eq, Show)

-- | The one slug that is not a catalog file: the major the student's own audit still marks as
-- needed. Reserved, so a catalog programme can never shadow it, and spelled once.
auditSlug :: String
auditSlug = "audit"

-- | The reserved entry. Its title names no major: which major it is, is the audit's business.
auditProgram :: ProgramRef
auditProgram = ProgramRef auditSlug "The major in your own degree audit" Readable

programsDir :: FilePath -> FilePath
programsDir dataDir = dataDir ++ "/programs"

-- | What a program file says about itself beyond its slots: its title, and whether the ingest
-- could read it.
data ProgramHead = ProgramHead (Maybe String) Bool (Maybe String)

instance FromJSON ProgramHead where
  parseJSON = withObject "program" $ \o ->
    ProgramHead <$> o .:? "title" <*> o .:? "readable" .!= True <*> o .:? "reason"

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

-- | Every catalog programme under a data directory, by slug, readable or not.
catalogPrograms :: FilePath -> IO [ProgramRef]
catalogPrograms dataDir = do
  let dir = programsDir dataDir
  there <- doesDirectoryExist dir
  if not there then pure [] else do
    names <- listDirectory dir
    let slugs = sortOn id [take (length n - 5) n | n <- names, ".json" `isSuffixOf` n]
    mapM (refOf dir) slugs
  where
    refOf dir s = do
      r <- eitherDecodeFileStrict (dir ++ "/" ++ s ++ ".json")
      pure $ case r of
        Right (ProgramHead t ok reason) ->
          ProgramRef s (fromMaybe (prettySlug s) t)
            (if ok then Readable else Unreadable (fromMaybe "no reason recorded" reason))
        Left e -> ProgramRef s (prettySlug s) (Unreadable ("its file does not parse: " ++ e))

-- | The catalog programmes there are requirements to plan from.
readablePrograms :: FilePath -> IO [ProgramRef]
readablePrograms dataDir = filter isReadable <$> catalogPrograms dataDir

-- | Everything the catalog lists, plus the audit's own major first. Unreadable programmes are in
-- here too: a client that only wants the plannable ones filters on 'isReadable'.
listPrograms :: FilePath -> IO [ProgramRef]
listPrograms dataDir = (auditProgram :) <$> catalogPrograms dataDir

-- | The programmes named on a command line, in the order given; no names means every one there are
-- requirements for. An unknown slug is an error naming what there was to choose from, and a slug
-- that is listed but could not be read is an error saying why, rather than an empty plan.
resolvePrograms :: FilePath -> [String] -> IO (Either String [ProgramRef])
resolvePrograms dataDir names = do
  known <- listPrograms dataDir
  pure $ case [n | n <- names, n `notElem` map prSlug known] of
    bad@(_ : _) -> Left ("unknown program(s) " ++ unwords bad ++ "; known: " ++ unwords (map prSlug known))
    [] -> case [p | n <- names, p <- known, prSlug p == n, not (isReadable p)] of
      p : _ -> Left (prSlug p ++ " is listed but has no requirements to plan from: " ++ why (prState p))
      [] -> Right (if null names then filter isReadable known else [p | n <- names, p <- known, prSlug p == n])
  where
    why (Unreadable r) = r
    why Readable = ""
