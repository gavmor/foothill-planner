{-# LANGUAGE DeriveGeneric #-}
-- | The facts behind the one-page brief: what to register for now, what Spring looks like under each
-- reading of the UCSC credit, and how soon each program could be finished.
module Brief
  ( Brief (..)
  , buildBriefWith
  , Card (..)
  , ProgramRow (..)
  , RouteRow (..)
  , buildBrief
  ) where

import Data.Aeson (ToJSON (..), genericToJSON)
import Data.Maybe (isNothing)
import GHC.Generics (Generic)

import PlanReport (World (..), loadWorld, programSlots, scenario)
import Planner (Config (..), Pick (..), Plan (..))
import Requirements (Prefs (..), Slot (..))
import Route (RouteFloor, degreeUnits, jsonOptions, offeringsOf, routeFloor)
import SankeyPlan (PathPlan (..), PickFacts (..), pickFacts, programPlans, titleCase)
import Schedule (Offering (..))
import Transcript (allCourses, cEarned)

-- | One course as the registration screen shows it.
data Card = Card
  { cdId, cdTitle :: String
  , cdUnits :: Double
  , cdWhen, cdCrn, cdSeats, cdWaitlist :: String
  , cdCheck :: Bool            -- ^ a human must check the prerequisite (placement)
  } deriving (Eq, Show, Generic)

-- | A program's Spring picks as the audit stands, and if Foothill accepts the UCSC credit.
data ProgramRow = ProgramRow { prProgram :: String, prAsIs :: [Card], prUcsc :: [Card] } deriving (Eq, Show, Generic)

-- | How soon a program could be finished on today's audit, and the units still to take.
data RouteRow = RouteRow
  { rrProgram :: String
  , rrFloor :: RouteFloor        -- ^ today's audit
  , rrFloorUcsc :: RouteFloor    -- ^ if Foothill accepts the assumed UCSC credit; chain only, the accepted units being unknown
  , rrUnitsLeft :: Double
  } deriving (Eq, Show, Generic)

data Brief = Brief
  { briefNow :: [Card]         -- ^ Winter courses that every plan takes: safe under every reading
  , briefWinter :: [ProgramRow]  -- ^ the rest of Winter, which depends on the UCSC ruling
  , briefSpring :: [ProgramRow]
  , briefRoutes :: [RouteRow]
  , briefCap :: Double         -- ^ units a quarter the floors assume
  } deriving (Eq, Show, Generic)

card :: Pick -> Card
card k = Card (ofId o) (titleCase (ofTitle o)) (fromRational (ofUnits o)) (pfWhen f) (pfCrn f) (pfSeats f) (pfWaitlist f) (pfCheck f)
  where
    o = pkOffer k
    f = pickFacts k

-- | @buildBrief dataDir foothillXml ucscXml terms programs@, programs as (catalog name, display name).
buildBrief :: FilePath -> FilePath -> FilePath -> [(String, FilePath)] -> [(String, String)] -> IO Brief
buildBrief dataDir foothill ucsc terms programs = loadWorld foothill ucsc terms >>= \w -> buildBriefWith w dataDir programs

-- | The same for a world already loaded.
buildBriefWith :: World -> FilePath -> [(String, String)] -> IO Brief
buildBriefWith w dataDir programs = do
  plans <- programPlans w dataDir programs
  routes <- mapM (route w) programs
  let cardsIn term p = [card k | k <- plPicks (ppPlan p), pkTerm k == term]
      common = case plans of
        [] -> []
        p0 : _ -> [c | c <- cardsIn 0 p0, all (\p -> cdId c `elem` map cdId (cardsIn 0 p)) plans]
  pure (Brief common (rows (\c -> cdId c `notElem` map cdId common) (cardsIn 0) plans) (rows (const True) (cardsIn 1) plans) routes (pMaxUnits (wPrefs w)))
  where
    -- programPlans gives each program's two plans in order: audit as is, then if UCSC counts
    rows keep cards (asIs : ucscPlan : rest) =
      ProgramRow (ppName asIs) (filter keep (cards asIs)) (filter keep (cards ucscPlan)) : rows keep cards rest
    rows _ _ _ = []
    route world (prog, name) = do
      ms <- programSlots world dataDir prog
      let floorFor assume remaining =
            let (cfg, _) = scenario world ms assume
            in routeFloor (pMaxUnits (wPrefs world)) (offeringsOf world) (cfgHeld cfg) [s | s <- cfgSlots cfg, isNothing (slWeight s)] remaining
          earned = fromRational (sum (map cEarned (allCourses (wFoothill world)))) :: Double
          left = degreeUnits - earned
      -- the units floor is only claimed for today's audit: how many units Foothill would accept is unknown
      pure (RouteRow name (floorFor False (Just left)) (floorFor True Nothing) left)

instance ToJSON Card where toJSON = genericToJSON jsonOptions
instance ToJSON ProgramRow where toJSON = genericToJSON jsonOptions
instance ToJSON RouteRow where toJSON = genericToJSON jsonOptions
instance ToJSON Brief where toJSON = genericToJSON jsonOptions
