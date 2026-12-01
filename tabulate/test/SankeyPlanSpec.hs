module SankeyPlanSpec (sankeyPlanTests) where

import TestPaths (foothillXml, ucscXml)
import Data.List (isInfixOf, nub)
import qualified Data.Map.Strict as M
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

import PlanReport (loadWorld, withCap)
import Planner (Pick (..), Plan (..))
import Programs (ProgramRef (..), auditProgram)
import Sankey
import SankeyPlan
import SankeySvg (Label (..))
import TestPaths (programRef)

programs :: [ProgramRef]
programs = [auditProgram, programRef "engineering"]

-- The four plans the infographic compares: two programs, each with and without UCSC credit counted.
fourPlans :: IO [PathPlan]
fourPlans = do
  w <- withCap 12 <$> loadWorld foothillXml ucscXml
         [("Winter 2027", "../data/schedule-2027W.json"), ("Spring 2027", "../data/schedule-2027S.json")]
  programPlans w "../data" programs

sankeyPlanTests :: TestTree
sankeyPlanTests = withResource fourPlans (const (pure ())) $ \plans -> testGroup "path graph from the planner"
  [ testCase "Winter courses, Spring courses, then the four degree paths" $ do
      ps <- plans
      let g = pathGraph ps
          layerCount ly = length [n | n <- pgNodes g, snLayer n == ly]
          layerOf i = head [snLayer n | n <- pgNodes g, snId n == i]
          springPicks = sum [length [k | k <- plPicks (ppPlan p), pkTerm k == 1] | p <- ps]
      assertEqual "layers" [4, 6, 4] (map layerCount [0, 1, 2])
      assertEqual "every link goes one column right" True (and [layerOf (slTarget l) == layerOf (slSource l) + 1 | l <- pgLinks g])
      assertEqual "one Spring course -> degree link per Spring pick" springPicks
        (length [l | l <- pgLinks g, layerOf (slTarget l) == 2])
  , testCase "flow is units: a path takes in its Spring units; a Winter course sends out its units once per plan" $ do
      ps <- plans
      let g = pathGraph ps
          inflow n = sum [slValue l | l <- pgLinks g, slTarget l == n]
          outflow n = sum [slValue l | l <- pgLinks g, slSource l == n]
          pathIds = [snId n | n <- pgNodes g, snLayer n == 2]
      assertEqual "Spring units" [fromIntegral (round (plUnits (ppPlan p) !! 1) :: Int) | p <- ps] (map inflow pathIds)
      let m = head [snId n | n <- pgNodes g, "MATH 48C" `isInfixOf` snId n]
      assertBool ("MATH 48C is five units in each of four plans, sent on in full: " ++ show (outflow m)) (abs (outflow m - 20) < 1e-9)
  , testCase "MATH 48C is one node feeding several Spring courses, never a degree directly" $ do
      g <- pathGraph <$> plans
      let m = [n | n <- pgNodes g, "MATH 48C" `isInfixOf` snId n]
          targets = [slTarget l | l <- pgLinks g, slSource l == snId (head m)]
          layerOf i = head [snLayer n | n <- pgNodes g, snId n == i]
      assertEqual "one node" 1 (length m)
      assertBool "several Spring courses" (length targets >= 2)
      assertEqual "all Spring" [1] (nub (map layerOf targets))
  , testCase "course labels carry the CRN and flag a placement check" $ do
      g <- pathGraph <$> plans
      let lab key = head [l | (i, l) <- M.toList (pgLabels g), key `isInfixOf` i]
      assertBool "CRN" ("30779" `isInfixOf` lbSub (lab "MATH 48C"))
      assertBool "seats" ("seats" `isInfixOf` lbSub (lab "MATH 48C"))
      assertBool "ENGL C1000 needs a placement check" (lbFlag (lab "ENGL C1000"))
      assertBool "MATH 48C does not" (not (lbFlag (lab "MATH 48C")))
  , testCase "course titles are title-cased, keep roman numerals, and fit beside the diagram" $ do
      g <- pathGraph <$> plans
      let courseTitles = [lbTitle l | (i, l) <- M.toList (pgLabels g), take 2 i /= "P:"]
      assertBool "MATH 48C reads Precalculus III" ("MATH 48C · Precalculus III" `elem` courseTitles)
      assertBool "a 41-character title is not cut" ("ENGL C1000 · Academic Reading and Writing" `elem` courseTitles)
      assertBool ("titles longer than 44 characters: " ++ show [t | t <- courseTitles, length t > 44]) (all ((<= 44) . length) courseTitles)
      assertBool "an ellipsis marks a shortened title" (any ((== '…') . last) courseTitles)
  , testCase "path nodes are labelled by program and scenario, in the order given" $ do
      g <- pathGraph <$> plans
      let pathLabels = [(lbTitle l, lbSub l) | n <- pgNodes g, snLayer n == 2, Just l <- [M.lookup (snId n) (pgLabels g)]]
      assertEqual "paths" [ (t, s) | p <- programs, let t = prTitle p, s <- ["audit as is", "if UCSC counts"] ]
                          (map (\(t, s) -> (t, trimEnd (takeWhile (/= '·') s))) pathLabels)
  , testCase "the graph lays out and every node id is unique" $ do
      g <- pathGraph <$> plans
      assertEqual "unique ids" (length (pgNodes g)) (length (nub (map snId (pgNodes g))))
      assertBool "layout ok" (either (const False) (const True) (layout (defaultParams (0, 0, 800, 400)) (pgNodes g) (pgLinks g)))
  ]
  where
    trimEnd = reverse . dropWhile (== ' ') . reverse
