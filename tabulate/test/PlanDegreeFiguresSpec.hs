-- | Plan.DegreeFigures: a degree figure is stated, or read off the audit's degree line, or refused.
module PlanDegreeFiguresSpec (planDegreeFiguresTests) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import Plan.DegreeFigures
import Plan.Facts (HalfUnits (..))
import Requirements (DegreeUnits (..))

-- | A 90-unit degree with 41 units applied and nothing in progress.
settled :: DegreeUnits
settled = DegreeUnits 90 41 0

planDegreeFiguresTests :: TestTree
planDegreeFiguresTests = testGroup "degree figures: stated, read off the audit, or refused"
  [ testCase "a stated figure wins, whatever the audit prints" $ do
      floorFigure (Just (HalfUnits 120)) (Just settled) @?= Right (Figure (HalfUnits 120) Stated)
      earnedFigure (Just (HalfUnits 0)) (Just settled { duInProgress = 5 }) @?= Right (Figure (HalfUnits 0) Stated)
  , testCase "left out, each is read off its own half of the degree line" $ do
      floorFigure Nothing (Just settled) @?= Right (Figure (HalfUnits 180) AuditRequired)
      earnedFigure Nothing (Just settled) @?= Right (Figure (HalfUnits 82) AuditApplied)
  , testCase "units in progress withhold the earned figure, not the floor" $ do
      let taking = settled { duInProgress = 4 }
      earnedFigure Nothing (Just taking) @?= Left InProgressUnits
      floorFigure Nothing (Just taking) @?= Right (Figure (HalfUnits 180) AuditRequired)
  , testCase "with no degree line there is nothing to read either from" $ do
      floorFigure Nothing Nothing @?= Left NoDegreeLine
      earnedFigure Nothing Nothing @?= Left NoDegreeLine
  , testCase "a printed figure that is not in half-units is refused, not rounded" $
      earnedFigure Nothing (Just settled { duApplied = 41.3 }) @?= Left (NotHalfUnits 41.3)
  ]
