{-# LANGUAGE OverloadedStrings #-}
-- | Requirement slots (from the Degree Works audit), user preferences, and UCSC-credit assumptions.
module Requirements
  ( Slot (..)
  , Prefs (..)
  , Assumption (..)
  , DegreeUnits (..)
  , toSlotValue
  , loadSlots
  , loadPrefs
  , parsePrefs
  , loadAssumptions
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), eitherDecodeFileStrict, object, withObject, withScientific, (.:), (.:?), (.!=), (.=), Value)
import Data.List (intercalate)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Toml
import Toml.Schema (FromValue (..), Result (..), optKey, parseTableFromValue, reqKey)

data Slot = Slot
  { slId        :: String
  , slLabel     :: String
  , slGroup     :: String     -- writing | math | major | ge | growth
  , slCount     :: Int
  , slDistinct  :: Bool       -- count>1 must come from different subjects
  , slCodes     :: [String]
  , slWeight    :: Maybe Double  -- only goal slots carry their own weight
  , slMinUnits  :: Maybe Rational  -- a unit-denominated choice ("Select 15 units"): the units it needs, exactly;
                                 -- slCount then still holds the class count the weighted planner reads
  , slMinCourses :: Maybe Int  -- explicit course floor alongside min_units; count remains the legacy estimate
  } deriving (Show, Eq)

-- | What an audit prints about the degree as a whole, pared down to what a plan's degree figures can
-- be defaulted from: the units the degree requires, the units the audit has applied to it, and the
-- units of the classes still in progress when it ran. A worksheet can count in-progress classes in
-- the applied figure -- Degree Works warns so on its transferable-units row -- and the degree line
-- does not say how many it counted, so those units are carried beside it rather than subtracted.
data DegreeUnits = DegreeUnits
  { duRequired   :: Rational
  , duApplied    :: Rational
  , duInProgress :: Rational   -- ^ 0 when the audit lists no class in progress
  } deriving (Show, Eq)

newtype SlotFile = SlotFile [Slot]

-- | The JSON shape the ingesters write (no weight; weights live in preferences). @min_units@ only when set,
-- as a plain number: the figures are the catalog's own decimals, which a 'Double' prints back exactly.
toSlotValue :: Slot -> Value
toSlotValue s = object $
  [ "id" .= slId s, "label" .= slLabel s, "group" .= slGroup s, "count" .= slCount s
  , "distinct_subjects" .= slDistinct s, "codes" .= slCodes s ]
  ++ ["min_units" .= (fromRational u :: Double) | Just u <- [slMinUnits s]]
  ++ ["min_courses" .= n | Just n <- [slMinCourses s]]

instance ToJSON Slot where
  toJSON = toSlotValue

instance FromJSON SlotFile where
  parseJSON = withObject "requirements" $ \o -> SlotFile <$> o .: "slots"

instance FromJSON Slot where
  parseJSON = withObject "slot" $ \o ->
    Slot <$> o .: "id"
         <*> o .:? "label" .!= ""
         <*> o .: "group"
         <*> o .:? "count" .!= 1
         <*> o .:? "distinct_subjects" .!= False
         <*> o .: "codes"
         <*> o .:? "weight"
         <*> (traverse (withScientific "min_units" (pure . toRational)) =<< o .:? "min_units")
         <*> o .:? "min_courses"

data Prefs = Prefs
  { pMaxUnits   :: Double
  , pWeights    :: [(String, Double)]
  , pUnitCost   :: Double      -- per unit taken: with weights tied, fewer units win
  , pCourseCost :: Double      -- per class taken: with weights tied, fewer classes win
  , pGoalSlots  :: [Slot]
  , pDoubleCount :: Bool       -- may one course fill a GE slot and a major slot at once?
  , pCapFixed   :: Bool        -- is the cap set in preferences? if not, it comes from the academic record
  } deriving (Show, Eq)

instance FromValue Prefs where
  fromValue = parseTableFromValue $ do
    mu <- optKey "max_units_per_term"
    ws <- reqKey "weights"
    uc <- fromMaybe 0.01 <$> optKey "unit_cost"
    cc <- fromMaybe 0.01 <$> optKey "course_cost"
    gs <- fromMaybe [] <$> optKey "goal_slots"
    dc <- fromMaybe True <$> optKey "double_count_ge_and_major"
    pure (Prefs (fromMaybe 12 mu) (M.toList (ws :: M.Map String Double)) uc cc gs dc (isJust (mu :: Maybe Double)))

instance FromValue Slot where
  fromValue = parseTableFromValue $
    Slot <$> reqKey "id"
         <*> (fromMaybe "" <$> optKey "label")
         <*> reqKey "group"
         <*> (fromMaybe 1 <$> optKey "count")
         <*> (fromMaybe False <$> optKey "distinct_subjects")
         <*> reqKey "codes"
         <*> optKey "weight"
         <*> pure Nothing
         <*> pure Nothing

data Assumption = Assumption
  { asUcsc       :: String       -- "WRIT 2"
  , asTes        :: String       -- the same course as Foothill's TES prints it: "WRITING PROGRAM 2"
  , asNote       :: String
  , asSlots      :: [String]
  , asEquivalent :: [String]     -- Foothill course codes treated as completed for prerequisites
  } deriving (Show, Eq)

newtype AssFile = AssFile [Assumption]

instance FromValue AssFile where
  fromValue = parseTableFromValue (AssFile <$> reqKey "assumptions")

instance FromValue Assumption where
  fromValue = parseTableFromValue $
    Assumption <$> reqKey "ucsc"
               <*> (fromMaybe "" <$> optKey "tes")
               <*> (fromMaybe "" <$> optKey "note")
               <*> (fromMaybe [] <$> optKey "grants_slots")
               <*> (fromMaybe [] <$> optKey "equivalent_to")

load :: FromJSON a => FilePath -> IO a
load f = eitherDecodeFileStrict f >>= either (\e -> fail (f ++ ": " ++ e)) pure

-- | Hand-edited configuration is TOML (comments allowed); generated data stays JSON.
loadToml :: FromValue a => FilePath -> IO a
loadToml f = do
  txt <- TIO.readFile f
  case Toml.decode txt of
    Success _ x -> pure x
    Failure es -> fail (f ++ ": " ++ intercalate "; " es)

loadSlots :: FilePath -> IO [Slot]
loadSlots f = (\(SlotFile s) -> s) <$> load f

loadPrefs :: FilePath -> IO Prefs
loadPrefs = loadToml

-- | Preferences from TOML text.
parsePrefs :: String -> Either String Prefs
parsePrefs src = case Toml.decode (T.pack src) of
  Success _ x -> Right x
  Failure es -> Left (intercalate "; " es)

loadAssumptions :: FilePath -> IO [Assumption]
loadAssumptions f = (\(AssFile a) -> a) <$> loadToml f
