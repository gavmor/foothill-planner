{-# LANGUAGE OverloadedStrings #-}
-- | The two degree figures a minimum-quarter plan stands on -- the unit floor, and the units already
-- earned toward it -- each either stated in the planning request or read off the audit's degree line.
--
-- Nothing is guessed. A figure that is neither stated nor readable is a 'Gap' saying why, and a
-- figure that was read says which printed number it is, so a plan can repeat where its floor came from.
-- The audit arrives here as 'DegreeUnits' and as nothing wider: three numbers are all this rule may
-- depend on.
module Plan.DegreeFigures
  ( Figure (..)
  , Basis (..)
  , Gap (..)
  , floorFigure
  , earnedFigure
  , basisNote
  , gapNote
  ) where

import Data.Text (Text)

import Plan.Adapt (rationalHalfUnits)
import Plan.Facts (HalfUnits)
import Requirements (DegreeUnits (..))

-- | Where a figure came from.
data Basis
  = Stated          -- ^ the planning request gave it
  | AuditRequired   -- ^ the audit's degree line, @Units required@
  | AuditApplied    -- ^ the audit's degree line, @Units applied@
  deriving (Eq, Show)

data Figure = Figure
  { figUnits :: HalfUnits
  , figBasis :: Basis
  } deriving (Eq, Show)

-- | Why a figure the request left out could not be read instead.
data Gap
  = NoDegreeLine          -- ^ no audit was read, or the one read prints no degree line
  | InProgressUnits       -- ^ the audit lists units in progress, which its applied figure can count
  | NotHalfUnits Rational -- ^ the printed figure is not a whole number of half-units
  deriving (Eq, Show)

-- | The degree's unit floor: as stated, else the audit's @Units required@. That is the audited
-- degree's floor, so it holds for a plan toward another program only if that program shares it;
-- 'basisNote' says so.
floorFigure :: Maybe HalfUnits -> Maybe DegreeUnits -> Either Gap Figure
floorFigure (Just stated) _ = Right (Figure stated Stated)
floorFigure Nothing printed = do
  degree <- maybe (Left NoDegreeLine) Right printed
  units <- halfUnits (duRequired degree)
  pure (Figure units AuditRequired)

-- | The units already earned toward the floor: as stated, else the audit's @Units applied@ -- but
-- only when the audit lists no units in progress. With any, the applied figure is not an earned one,
-- and the degree line does not say by how much.
earnedFigure :: Maybe HalfUnits -> Maybe DegreeUnits -> Either Gap Figure
earnedFigure (Just stated) _ = Right (Figure stated Stated)
earnedFigure Nothing printed = do
  degree <- maybe (Left NoDegreeLine) Right printed
  if duInProgress degree > 0 then Left InProgressUnits else pure ()
  units <- halfUnits (duApplied degree)
  pure (Figure units AuditApplied)

halfUnits :: Rational -> Either Gap HalfUnits
halfUnits r = maybe (Left (NotHalfUnits r)) Right (rationalHalfUnits r)

basisNote :: Basis -> Text
basisNote Stated = "stated in the planning request"
basisNote AuditRequired =
  "read from the audit's degree line (Units required); it is the audited degree's floor, and holds for the chosen program only if that program has the same one"
basisNote AuditApplied = "read from the audit's degree line (Units applied); the audit lists no in-progress units"

gapNote :: Gap -> Text
gapNote NoDegreeLine = "no audit was read that prints the degree's 'Units required: N  Units applied: M' line"
gapNote InProgressUnits = "the audit lists in-progress units, which its 'Units applied' figure can count without saying how many"
gapNote (NotHalfUnits _) = "the figure on the audit's degree line is not a whole number of half-units"
