module RouteSpec (routeTests) where

import TestPaths (foothillXml, ucscXml)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

import PlanReport (World (..), loadWorld, programSlots, scenario, withCap)
import Programs (auditSlug)
import Planner (Config (..))
import Requirements (Slot (..))
import Route
import Schedule (Offering (..))
import Transcript (allCourses, cEarned)

-- A course with a prerequisite string and nothing else.
course :: String -> String -> Offering
course i prereq = Offering i i 4 "4 units" "" prereq "" "" []

catalog :: M.Map String Offering
catalog = M.fromList [(ofId o, o) | o <- [a, b, c, d, e, f, h, i, j, k]]
  where
    a = course "AA 1" ""
    b = course "BB 1" "Prerequisite: AA 1."
    c = course "CC 1" "Prerequisite: BB 1."
    d = course "DD 1" "Prerequisite: AA 1 or BB 1."
    e = course "EE 1" "Prerequisite: AA 1 and CC 1."
    f = course "FF 1" "Prerequisite: XX 9."
    h = course "HH 1" "Prerequisite: CC 1 or ZZ 1."
    i = course "II 1" "Prerequisite: JJ 1 or KK 1."
    j = course "JJ 1" "Placement by assessment."
    k = course "KK 1" "Prerequisite: AA 1."

slot :: String -> [String] -> Slot
slot i codes = Slot i i "math" 1 False codes Nothing Nothing Nothing

-- Winter 2027 and Spring 2027 are the planned terms; later quarters follow Fall, Winter, Spring.
fourPlans :: IO World
fourPlans = withCap 12 <$> loadWorld foothillXml ucscXml
  [("Winter 2027", "../data/schedule-2027W.json"), ("Spring 2027", "../data/schedule-2027S.json")]

routeTests :: TestTree
routeTests = testGroup "Route to the degree"
  [ testGroup "prerequisite chains"
      [ testCase "a chain runs from the first course not yet held up to the target" $ do
          assertEqual "none held" ["AA 1", "BB 1", "CC 1"] (chainTo catalog S.empty "CC 1")
          assertEqual "A held" ["BB 1", "CC 1"] (chainTo catalog (S.fromList ["AA 1"]) "CC 1")
          assertEqual "B held" ["CC 1"] (chainTo catalog (S.fromList ["BB 1"]) "CC 1")
      , testCase "a course already held has no chain" $
          assertEqual "held" [] (chainTo catalog (S.fromList ["CC 1"]) "CC 1")
      , testCase "any one alternative of an 'or' will do, so the shorter chain wins" $
          assertEqual "or" ["AA 1", "DD 1"] (chainTo catalog S.empty "DD 1")
      , testCase "'and' clauses run side by side: the longest decides" $
          assertEqual "and" ["AA 1", "BB 1", "CC 1", "EE 1"] (chainTo catalog S.empty "EE 1")
      , testCase "a prerequisite the schedule doesn't list still counts as a step" $
          assertEqual "unlisted" ["XX 9", "FF 1"] (chainTo catalog S.empty "FF 1")
      , testCase "an 'or' prefers alternatives the schedule lists: an unlisted one may not be offered at all" $
          assertEqual "listed wins" ["AA 1", "BB 1", "CC 1", "HH 1"] (chainTo catalog S.empty "HH 1")
      , testCase "alternatives of equal length: the one met by named courses beats one that needs a human check" $
          assertEqual "tie" ["KK 1", "II 1"] (chainTo catalog (S.fromList ["AA 1"]) "II 1")
      ]
  , testGroup "quarters"
      [ testCase "Winter and Spring 2027, then Fall, Winter, Spring" $
          assertEqual "labels" ["Winter 2027", "Spring 2027", "Fall 2027", "Winter 2028", "Spring 2028", "Fall 2028"]
            (map quarterLabel [0 .. 5])
      , testCase "units set a floor of their own: quarters needed at the cap" $ do
          assertEqual "49 at 12" 5 (unitQuarters 12 49)
          assertEqual "48 at 12" 4 (unitQuarters 12 48)
          assertEqual "none left" 0 (unitQuarters 12 0)
      ]
  , testGroup "floor from the slots"
      [ testCase "the critical slot sets the chain floor, via its easiest option" $ do
          let rf = routeFloor 12 catalog S.empty [slot "s1" ["CC 1"], slot "s2" ["DD 1", "EE 1"], slot "s3" ["AA 1"]] Nothing
          assertEqual "chain" ["AA 1", "BB 1", "CC 1"] (rfChain rf)
          assertEqual "quarters" 3 (rfQuarters rf)
          assertEqual "finish" "Fall 2027" (rfFinish rf)
      , testCase "units can be the binding floor" $ do
          let rf = routeFloor 12 catalog S.empty [slot "s3" ["AA 1"]] (Just 49)
          assertEqual "chain quarters" 1 (rfChainQuarters rf)
          assertEqual "unit quarters" (Just 5) (rfUnitQuarters rf)
          assertEqual "finish" "Spring 2028" (rfFinish rf)
      , testCase "nothing left to take finishes in the first quarter" $
          assertEqual "finish" "Winter 2027" (rfFinish (routeFloor 12 catalog S.empty [] Nothing))
      ]
  , withResource fourPlans (const (pure ())) $ \world -> testGroup "on the real audit"
      [ testCase "the audit's 41 earned units, so 49 of the degree's 90 remain" $ do
          w <- world
          assertEqual "earned" 41 (sum (map cEarned (allCourses (wFoothill w))))
          assertEqual "remaining" 49 (degreeUnits - 41)
      , testCase "engineering: the math chain from Precalculus III to Calculus IV decides the finish" $ do
          w <- world
          ms <- programSlots w "../data" "engineering"
          let (cfg, _) = scenario w ms False
              rf = routeFloor 12 (offeringsOf w) (cfgHeld cfg) [s | s <- cfgSlots cfg, slWeight s == Nothing] (Just (degreeUnits - 41))
          assertEqual "chain" ["MATH 48C", "MATH 1A", "MATH 1B", "MATH 1C", "MATH 1D"] (rfChain rf)
          assertEqual "finish" "Spring 2028" (rfFinish rf)
      , testCase "theatre: units, not prerequisites, set the floor" $ do
          w <- world
          ms <- programSlots w "../data" auditSlug
          let (cfg, _) = scenario w ms False
              rf = routeFloor 12 (offeringsOf w) (cfgHeld cfg) [s | s <- cfgSlots cfg, slWeight s == Nothing] (Just (degreeUnits - 41))
          assertEqual "unit quarters" (Just 5) (rfUnitQuarters rf)
          assertBool ("chain quarters should not exceed the unit floor: " ++ show (rfChain rf)) (rfChainQuarters rf <= 5)
          assertEqual "finish" "Spring 2028" (rfFinish rf)
      ]
  ]
