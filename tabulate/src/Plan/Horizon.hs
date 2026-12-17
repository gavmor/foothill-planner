{-# LANGUAGE OverloadedStrings #-}
-- | Laying a run of consecutive calendar quarters over the schedule snapshots that exist
-- (docs/degree-planner-design.md §4). Pure: the caller says which snapshots it has, by term code, and gets
-- back what each quarter of the horizon stands on, which snapshots to load and how, and the scenario's
-- 'OfferingProjection'.
--
-- A quarter is published when exactly one snapshot carries its own term code. Nothing else is ever treated as
-- that quarter's schedule. Under 'ProjectUnpublished' a quarter with no snapshot of its own takes the course
-- list of the latest snapshot of the same season, which must be from an earlier year, and a season with no
-- snapshot at all runs nothing. A projected quarter has no sections, seats or meeting times.
module Plan.Horizon
  ( Quarter
  , parseTermCode, termCode, nextQuarter
  , HorizonMode (..), QuarterBasis (..), HorizonQuarter (..), HorizonError (..)
  , layoutHorizon, publishedRuns
  , quarterIsPublished
  , horizonProjection, horizonSnapshots
  , renderQuarter, renderQuarterRead, renderHorizonError
  ) where

import Data.Char (isDigit)
import Data.List (nub, sortOn)
import qualified Data.Map.Strict as M
import Data.Ord (Down (..))
import Data.Text (Text)
import qualified Data.Text as T

import Plan.Adapt (SnapshotUse (..))
import Plan.Facts
import Plan.Scenario (OfferingProjection (..), SeasonProjection (..))

-- | A calendar quarter: the year its term code carries, and its season.
type Quarter = (Int, Season)

-- | @\"2027W\"@. Summer is written @M@ or @U@.
parseTermCode :: Text -> Maybe Quarter
parseTermCode code = case T.unpack code of
  [a, b, c, d, suffix] | all isDigit [a, b, c, d] -> (,) (read [a, b, c, d]) <$> season suffix
  _ -> Nothing
  where
    season s = case s of
      'W' -> Just Winter
      'S' -> Just Spring
      'M' -> Just Summer
      'U' -> Just Summer
      'F' -> Just Fall
      _ -> Nothing

termCode :: Quarter -> Text
termCode (year, season) = T.pack (show year) <> case season of
  Winter -> "W"
  Spring -> "S"
  Summer -> "M"
  Fall -> "F"

-- | Calendar order within a year is Winter, Spring, Summer, Fall.
nextQuarter :: Quarter -> Quarter
nextQuarter (year, season) = case season of
  Winter -> (year, Spring)
  Spring -> (year, Summer)
  Summer -> (year, Fall)
  Fall -> (year + 1, Winter)

data HorizonMode
  = PublishedOnly        -- ^ every quarter needs its own snapshot
  | ProjectUnpublished   -- ^ a quarter without one is projected from an earlier year
  deriving (Eq, Show)

-- | What one horizon quarter's offerings stand on.
data QuarterBasis
  = PublishedSnapshot        -- ^ its own snapshot: real sections
  | ProjectedFrom TermId     -- ^ the course list of this earlier snapshot of the same season
  | NoSeasonSnapshot         -- ^ no snapshot of the season exists: the quarter runs nothing
  deriving (Eq, Show)

data HorizonQuarter = HorizonQuarter
  { hqTerm :: TermId      -- ^ the snapshot's own code when published, the canonical code otherwise
  , hqSeason :: Season
  , hqBasis :: QuarterBasis
  } deriving (Eq, Show)

data HorizonError
  = NoQuartersRequested
  | NotOnePublishedSnapshot [TermId]         -- ^ quarters with no snapshot, or several, in horizon order
  | ProjectionSourceNotEarlier TermId TermId -- ^ the quarter, and the later snapshot that would stand in for it
  deriving (Eq, Show)

quarterIsPublished :: HorizonQuarter -> Bool
quarterIsPublished q = hqBasis q == PublishedSnapshot

-- | @count@ consecutive quarters from @start@, over the snapshots named by their term codes. A code that is
-- not a term code names no quarter and is ignored.
layoutHorizon :: HorizonMode -> [TermId] -> Quarter -> Int -> Either HorizonError [HorizonQuarter]
layoutHorizon mode snapshots start count
  | count < 1 = Left NoQuartersRequested
  | not (null unusable) = Left (NotOnePublishedSnapshot unusable)
  | otherwise = traverse place quarters
  where
    quarters = take count (iterate nextQuarter start)
    dated = [(q, t) | t@(TermId code) <- nub snapshots, Just q <- [parseTermCode code]]
    own q = [t | (q', t) <- dated, q' == q]
    unusable = [TermId (termCode q) | q <- quarters, wrong (length (own q))]
    wrong n = case mode of
      PublishedOnly -> n /= 1
      ProjectUnpublished -> n > 1
    latestOf season = case sortOn (Down . fst) [(year, t) | ((year, s), t) <- dated, s == season] of
      newest : _ -> Just newest
      [] -> Nothing
    place q@(year, season) = case own q of
      t : _ -> Right (HorizonQuarter t season PublishedSnapshot)
      [] ->
        let term = TermId (termCode q)
        in case latestOf season of
             Nothing -> Right (HorizonQuarter term season NoSeasonSnapshot)
             Just (sourceYear, source)
               | sourceYear < year -> Right (HorizonQuarter term season (ProjectedFrom source))
               | otherwise -> Left (ProjectionSourceNotEarlier term source)

-- | The snapshots as runs of consecutive calendar quarters, earliest first: what a 'PublishedOnly' horizon can
-- cover from each start. A snapshot years from the rest is a run of its own, and so visibly not part of theirs.
publishedRuns :: [TermId] -> [[TermId]]
publishedRuns snapshots = map (map snd) (foldr step [] ordered)
  where
    ordered = sortOn (calendar . fst) (nub [(q, t) | t@(TermId code) <- snapshots, Just q <- [parseTermCode code]])
    calendar (year, season) = (year, length (takeWhile (/= season) [Winter, Spring, Summer, Fall]))
    step entry (run@((next, _) : _) : runs) | nextQuarter (fst entry) == next = (entry : run) : runs
    step entry runs = [entry] : runs

-- | The scenario's projection for a laid-out horizon: one source per season, by construction.
horizonProjection :: [HorizonQuarter] -> OfferingProjection
horizonProjection quarters
  | M.null bySeason = ExactSchedulesOnly
  | otherwise = ProjectBySeason bySeason
  where
    bySeason = M.fromList $
      [(hqSeason q, ProjectFrom source) | q <- quarters, ProjectedFrom source <- [hqBasis q]]
        ++ [(hqSeason q, NothingOffered) | q <- quarters, hqBasis q == NoSeasonSnapshot]

-- | The snapshots a laid-out horizon reads, in precedence order: each published quarter's own schedule, then
-- each projection source as a historical course list. One snapshot can appear in both roles.
horizonSnapshots :: [HorizonQuarter] -> [(TermId, Season, SnapshotUse)]
horizonSnapshots quarters =
  [(hqTerm q, hqSeason q, UseExact) | q <- quarters, quarterIsPublished q]
    ++ nub [(source, hqSeason q, UseHistorical) | q <- quarters, ProjectedFrom source <- [hqBasis q]]

renderQuarter :: HorizonQuarter -> Text
renderQuarter = renderQuarterRead (const Nothing)

-- | 'renderQuarter', with what is known of each published quarter's reading (live or saved, and how
-- old) said in place of the bare word.
renderQuarterRead :: (TermId -> Maybe Text) -> HorizonQuarter -> Text
renderQuarterRead reading q = unTerm (hqTerm q) <> case hqBasis q of
  PublishedSnapshot -> maybe " (published snapshot)" (\r -> " (published schedule: " <> r <> ")") (reading (hqTerm q))
  ProjectedFrom source ->
    " (projected: the course list of " <> unTerm source <> ", with no sections, seats or meeting times)"
  NoSeasonSnapshot ->
    " (projected: no " <> T.toLower (T.pack (show (hqSeason q))) <> " snapshot exists, so nothing is offered)"

renderHorizonError :: HorizonError -> Text
renderHorizonError err = case err of
  NoQuartersRequested -> "the horizon needs at least one quarter"
  NotOnePublishedSnapshot terms ->
    "each consecutive calendar quarter must have exactly one published snapshot; missing or ambiguous: "
      <> T.intercalate ", " (map unTerm terms) <> " (summer is included)"
  ProjectionSourceNotEarlier term source ->
    unTerm term <> " has no snapshot of its own, and the only one of its season (" <> unTerm source
      <> ") is from a later year; a quarter is projected only from an earlier one"

unTerm :: TermId -> Text
unTerm (TermId t) = t
