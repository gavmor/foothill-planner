module Main (main) where

import TestPaths (ucscXml, private)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (assertBool, assertEqual, assertFailure, testCase)

import Report (Summary (..), fixed, summary, termMismatches)
import ConfigSpec (configTests)
import SankeySpec (sankeyTests)
import SankeyPlanSpec (sankeyPlanTests)
import SankeySvgSpec (sankeySvgTests)
import SankeyJsonSpec (sankeyJsonTests)
import RouteSpec (routeTests)
import BriefSpec (briefTests)
import BriefSvgSpec (briefSvgTests)
import RiverSpec (riverTests)
import RoadPageSpec (roadPageTests)
import CapacitySpec (capacityTests)
import PatSpec (patTests)
import TesSpec (tesTests)
import IngestSpec (ingestTests)
import OptionsSpec (optionsTests)
import FreshnessSpec (freshnessTests)
import CatalogSpec (catalogTests)
import AuditFormatSpec (auditFormatTests)
import AuditWebSpec (auditWebTests)
import PlannerSpec (plannerTests)
import InvariantSpec (invariantTests)
import SlugGuardSpec (slugGuardTests)
import PlanIRSpec (planIRTests)
import PlanCompileSpec (planCompileTests)
import PlanAdaptSpec (planAdaptTests)
import PlanSolveSpec (planSolveTests)
import PlanSessionSpec (planSessionTests)
import PlanCliSpec (planCliTests)
import PlanHorizonSpec (planHorizonTests)
import PlanHorizonLayoutSpec (planHorizonLayoutTests)
import PlanDegreeFiguresSpec (planDegreeFiguresTests)
import PlanHighsSpec (planHighsTests)
import Transcript

-- Figures below were read off the UCSC unofficial transcript PDF (printed totals), not derived by this code.
loadUcsc :: IO Transcript
loadUcsc = do
  src <- readFile ucscXml
  either (assertFailure . ("parse: " ++)) pure (parseTranscript src)

main :: IO ()
main = defaultMain $ testGroup "all" [plannerTests, optionsTests, invariantTests, slugGuardTests, ingestTests, freshnessTests, catalogTests, auditFormatTests, auditWebTests, configTests, tesTests, sankeyTests, sankeySvgTests, sankeyJsonTests, private "sankey plan" sankeyPlanTests, private "route" routeTests, private "brief" briefTests, briefSvgTests, riverTests, roadPageTests, private "ucsc transcript" ucscTests, capacityTests, patTests, planIRTests, planCompileTests, planAdaptTests, planSolveTests, planSessionTests, planCliTests, planHorizonTests, planHorizonLayoutTests, planDegreeFiguresTests, planHighsTests]

ucscTests :: TestTree
ucscTests = testGroup "ucsc.pesc.xml"
  [ testCase "8 terms, 24 courses" $ do
      t <- loadUcsc
      assertEqual "terms" 8 (length (trTerms t))
      assertEqual "courses" 24 (sCourses (summary t))
  , testCase "70 earned units, 65 at C- or better, 5 at grade D" $ do
      s <- summary <$> loadUcsc
      assertEqual "earned" 70 (sEarned s)
      assertEqual "creditworthy" 65 (sCreditworthy s)
      assertEqual "D units" 5 (sGradeDUnits s)
  , testCase "career GPA recomputes to the printed 2.05" $ do
      t <- loadUcsc
      assertEqual "calc" (Just "2.05") (fixed 2 <$> sGpa (summary t))
      assertEqual "printed" (Just "2.05") (fixed 2 <$> trPrintedGpa t)
  , testCase "every term GPA recomputes to the printed value" $ do
      t <- loadUcsc
      assertEqual "mismatching terms" [] (termMismatches t)
  , testCase "fixed rounds half up" $ do
      assertEqual "2.345" "2.35" (fixed 2 (2345 / 1000))
      assertEqual "5" "5.00" (fixed 2 5)
      assertBool "negative" (fixed 1 (-1 / 4) == "-0.3")
  ]
