{-# LANGUAGE DeriveGeneric #-}
-- | How soon could the degree be finished? Two floors, neither a schedule:
--
-- * the prerequisite chain: the longest run of courses that must each follow the one before, because each is
--   a prerequisite of the next;
-- * the units: what is left of the degree's units, at so many a quarter.
--
-- The later of the two bounds the finish from below. Both assume each course in a chain is offered every
-- quarter, which the schedule (Winter and Spring 2027 only) cannot confirm.
module Route
  ( chainTo
  , quarterLabel
  , unitQuarters
  , degreeUnits
  , RouteFloor (..)
  , routeFloor
  , offeringsOf
  , jsonOptions
  ) where

import Data.Aeson (Options (..), ToJSON (..), defaultOptions, genericToJSON)
import Data.Char (isLower, toLower)
import Data.List (foldl', minimumBy)
import GHC.Generics (Generic)
import qualified Data.Map.Strict as M
import Data.Ord (comparing)
import qualified Data.Set as S

import PlanReport (World (..))
import Prereq (PrereqStatus (..), clauses, codesIn, prereqStatus)
import Requirements (Slot (..))
import Schedule (Offering (..))

-- | Units an associate degree needs (the audit reads "41 of 90").
degreeUnits :: Double
degreeUnits = 90

-- | Every course the loaded schedules list, by code; the first term that lists a course wins.
offeringsOf :: World -> M.Map String Offering
offeringsOf w = M.fromListWith (\_ old -> old) [(ofId o, o) | term <- wOfferings w, o <- term]

-- | The courses to take, in order, to take @target@: its longest prerequisite chain, ending in @target@.
-- Courses already held end a chain; any one alternative of an "or" will do, so the shortest is used; "and"
-- clauses run side by side, so the longest decides. A prerequisite the schedule doesn't list is one step.
chainTo :: M.Map String Offering -> S.Set String -> String -> [String]
chainTo offs held = go (12 :: Int)
  where
    go fuel c
      | c `S.member` held = []
      | fuel == 0 = [c]
      | otherwise = longest (map (clauseChain fuel) (clausesOf c)) ++ [c]
    clausesOf c = maybe [] (map codesIn . clauses . ofPrereq) (M.lookup c offs)
    -- Of the alternatives, those the schedule lists come first: an unlisted one may not be offered at all.
    -- Shortest chain wins; among equals, a course whose prerequisites are met by named courses beats one
    -- that needs a human check (placement, "or equivalent" prose).
    clauseChain fuel alts
      | null alts || any (`S.member` held) alts = []
      | otherwise = snd (minimumBy (comparing fst) [((length ch, rank a), ch) | a <- preferListed alts, let ch = go (fuel - 1) a])
    rank a = case M.lookup a offs of
      Just o | prereqStatus held (ofPrereq o) == PrOK -> 0 :: Int
      _ -> 1
    preferListed alts = case filter (`M.member` offs) alts of
      [] -> alts
      listed -> listed
    longest = foldl' (\best x -> if length x > length best then x else best) []

-- | Quarter 0 is Winter 2027, then Spring 2027, Fall 2027, Winter 2028, and so on (no summers).
quarterLabel :: Int -> String
quarterLabel n = (["Winter", "Spring", "Fall"] !! (n `mod` 3)) ++ " " ++ show (2027 + n `div` 3)

-- | Quarters needed to take @remaining@ units at @cap@ units a quarter.
unitQuarters :: Double -> Double -> Int
unitQuarters cap remaining = ceiling (remaining / cap)

data RouteFloor = RouteFloor
  { rfChain :: [String]            -- ^ the critical prerequisite chain
  , rfChainQuarters :: Int
  , rfUnitQuarters :: Maybe Int    -- ^ known only when the remaining units are
  , rfQuarters :: Int              -- ^ the later of the two
  , rfFinish :: String             -- ^ the quarter the last of them falls in
  } deriving (Eq, Show, Generic)

-- | Floors for the slots still unmet: each slot is met by its easiest option, and the slot with the longest
-- chain is critical.
routeFloor :: Double -> M.Map String Offering -> S.Set String -> [Slot] -> Maybe Double -> RouteFloor
routeFloor cap offs held slots remaining = RouteFloor chain chainQ unitQ quarters finish
  where
    -- A slot is met by its easiest option among the courses the schedule lists; only when none is listed
    -- (nothing to go on) are all its codes considered.
    slotChain s = case [chainTo offs held c | c <- listedFirst (slCodes s)] of
      [] -> []
      cs -> minimumBy (comparing length) cs
    listedFirst codes = case filter (`M.member` offs) codes of
      [] -> codes
      listed -> listed
    chain = foldl' (\best s -> let x = slotChain s in if length x > length best then x else best) [] slots
    chainQ = length chain
    unitQ = fmap (unitQuarters cap) remaining
    quarters = max chainQ (maybe 0 id unitQ)
    finish = quarterLabel (max 0 (quarters - 1))

-- | Field names as an outside reader would write them: the record prefix dropped, the rest lower-camel.
-- "rfChainQuarters" becomes "chainQuarters".
jsonOptions :: Options
jsonOptions = defaultOptions { fieldLabelModifier = lowerFirst . dropWhile isLower }
  where lowerFirst (c : cs) = toLower c : cs
        lowerFirst [] = []

instance ToJSON RouteFloor where
  toJSON = genericToJSON jsonOptions
