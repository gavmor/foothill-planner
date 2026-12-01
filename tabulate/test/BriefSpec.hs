module BriefSpec (briefTests) where

import TestPaths (foothillXml, ucscXml)
import Data.Aeson (Value (..), decode, encode)
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.List (sort)
import qualified Data.Vector as V
import Test.Tasty (TestTree, testGroup, withResource)
import Test.Tasty.HUnit (assertBool, assertEqual, testCase)

import Brief
import PlanReport (loadWorld, withCap)
import Programs (ProgramRef (..), auditProgram)
import Route (RouteFloor (..))
import TestPaths (programRef)

programs :: [ProgramRef]
programs = [auditProgram, programRef "engineering"]

load :: IO Brief
load = do
  w <- withCap 12 <$> loadWorld foothillXml ucscXml
         [("Winter 2027", "../data/schedule-2027W.json"), ("Spring 2027", "../data/schedule-2027S.json")]
  buildBriefWith w "../data" programs

briefTests :: TestTree
briefTests = withResource load (const (pure ())) $ \brief -> testGroup "Brief"
  [ testCase "what to register for now is the one Winter course every plan takes" $ do
      b <- brief
      assertEqual "ids" ["MATH 48C"] (map cdId (briefNow b))
  , testCase "each card carries what you need to register: title, CRN, meeting, seats" $ do
      b <- brief
      let m = head (briefNow b)
      assertEqual "title" "Precalculus III" (cdTitle m)
      assertEqual "crn" "30779" (cdCrn m)
      assertEqual "units" 5 (cdUnits m)
      assertBool ("meeting: " ++ cdWhen m) ("1:30" `elemInfix` cdWhen m)
      assertBool ("seats: " ++ cdSeats m) ("12 of 40" `elemInfix` cdSeats m)
      assertBool ("waitlist: " ++ cdWaitlist m) ("10 of 10 waitlist" `elemInfix` cdWaitlist m)
  , testCase "no placement check on MATH 48C" $ do
      b <- brief
      assertEqual "flags" [False] (map cdCheck (briefNow b))
  , testCase "the second Winter course depends on the UCSC ruling, program by program" $ do
      b <- brief
      assertEqual "programs" (map prTitle programs) (map prProgram (briefWinter b))
      assertEqual "audit as is: English first, in both" [["ENGL C1000"], ["ENGL C1000"]] (map (map cdId . prAsIs) (briefWinter b))
      assertEqual "if UCSC counts" [["STAT C1000"], ["ENGL C1003"]] (map (map cdId . prUcsc) (briefWinter b))
      assertEqual "the placement check follows the English course" [True, True] (map (and . map cdCheck . prAsIs) (briefWinter b))
  , testCase "Spring: one row per program, the picks as the audit stands" $ do
      b <- brief
      assertEqual "programs" (map prTitle programs) (map prProgram (briefSpring b))
      assertEqual "theatre" (sort ["THTR 20A", "ENGL C1003"]) (sort (map cdId (prAsIs (head (briefSpring b)))))
      assertEqual "engineering" (sort ["MATH 1A", "ENGL C1003"]) (sort (map cdId (prAsIs (briefSpring b !! 1))))
  , testCase "Spring: the same rows again if Foothill accepts the UCSC credit" $ do
      b <- brief
      assertEqual "rows" 2 (length (map prUcsc (briefSpring b)))
      assertBool "each has picks" (all (not . null . prUcsc) (briefSpring b))
  , testCase "route: engineering is held to Spring 2028 by the math chain" $ do
      b <- brief
      let r = rrFloor (briefRoutes b !! 1)
      assertEqual "chain" ["MATH 48C", "MATH 1A", "MATH 1B", "MATH 1C", "MATH 1D"] (rfChain r)
      assertEqual "finish" "Spring 2028" (rfFinish r)
  , testCase "the whole brief is available as JSON an outside reader can follow: short names, nothing lost" $ do
      b <- brief
      case decode (encode b) :: Maybe Value of
        Just (Object o) -> do
          assertEqual "keys" ["cap", "now", "routes", "spring", "winter"] (sort (map K.toString (KM.keys o)))
          case KM.lookup (K.fromString "routes") o of
            Just (Array rs) -> case V.toList rs of
              [_, Object eng] -> case KM.lookup (K.fromString "floor") eng of
                Just (Object f) -> assertEqual "floor keys" ["chain", "chainQuarters", "finish", "quarters", "unitQuarters"] (sort (map K.toString (KM.keys f)))
                other -> assertBool ("floor: " ++ show other) False
              other -> assertBool ("routes: " ++ show other) False
            other -> assertBool ("routes: " ++ show other) False
        other -> assertBool ("brief JSON: " ++ show other) False
  , testCase "route: theatre is held to Spring 2028 by units: 49 left at 12 a quarter" $ do
      b <- brief
      let row = head (briefRoutes b)
      assertEqual "left" 49 (rrUnitsLeft row)
      assertEqual "unit quarters" (Just 5) (rfUnitQuarters (rrFloor row))
      assertEqual "finish" "Spring 2028" (rfFinish (rrFloor row))
  , testCase "route if UCSC counts: engineering's math chain is untouched, so it stays chain-locked" $ do
      b <- brief
      let row = briefRoutes b !! 1
      assertEqual "chain" ["MATH 48C", "MATH 1A", "MATH 1B", "MATH 1C", "MATH 1D"] (rfChain (rrFloorUcsc row))
      assertEqual "no unit floor is claimed when the accepted units are unknown" Nothing (rfUnitQuarters (rrFloorUcsc row))
  , testCase "route if UCSC counts: theatre's chain is no longer than on today's audit" $ do
      b <- brief
      let row = head (briefRoutes b)
      assertBool "no longer" (rfChainQuarters (rrFloorUcsc row) <= rfChainQuarters (rrFloor row))
  ]
  where
    elemInfix needle hay = any (\i -> take (length needle) (drop i hay) == needle) [0 .. length hay]
