{-# LANGUAGE OverloadedStrings #-}
-- | Consumer-facing contract of @plan-min@: help text, required graduation facts, explicit clearances and
-- their provenance, key validation, unused-key rejection, and the program list.
module PlanCliSpec (planCliTests) where

import Data.List (isInfixOf)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

import Plan.CLI
import Plan.Facts
import Plan.IR
import Plan.Session (HorizonTerm (..))

planCliTests :: TestTree
planCliTests = testGroup "Plan.CLI"
  [ testGroup "help and validation"
      [ testCase "--help is a successful parse and the usage is discoverable" $ do
          opts <- parsed ["--help"]
          oHelp opts @?= True
          validateOpts opts @?= Right ()
          let text = usage
          assertBool "--clear in help" ("--clear" `isInfixOf` text)
          assertBool "--list-programs in help" ("--list-programs" `isInfixOf` text)
          assertBool "--list-clearances in help" ("--list-clearances" `isInfixOf` text)
          assertBool "unit cap help" ("--unit-cap" `isInfixOf` text)
          assertBool "no account/network promise" ("No account, sign-in, registration or network is used." `isInfixOf` text)
          assertBool "fictional fixture example" ("test/fixtures/students" `isInfixOf` text)
      , testCase "a plan requires the graduation floor, scope and qualifying units; none are defaulted" $ do
          expectLeft "--degree-floor" (validateOpts inputOnly)
          expectLeft "--degree-scope" (validateOpts (inputOnly { oDegreeFloor = Just 90 }))
          expectLeft "--qualifying-earned" (validateOpts (inputOnly { oDegreeFloor = Just 90, oDegreeScopeText = Just "AS" }))
      , testCase "a complete plan validates" $
          validateOpts (inputOnly { oDegreeFloor = Just 90, oDegreeScopeText = Just "AS", oQualifyingEarned = Just 79 })
            @?= Right ()
      , testCase "listing modes do not need degree facts" $ do
          validateOpts defaultOpts { oHelp = True } @?= Right ()
          validateOpts defaultOpts { oListPrograms = True } @?= Right ()
          validateOpts defaultOpts { oListClearances = True, oFixture = Just "fixture", oProgram = Just "slug", oTerms = [HorizonTerm (TermId "2027W") Winter True] } @?= Right ()
      , testCase "a program is required" $
          expectLeft "--program" (validateOpts defaultOpts { oFixture = Just "fixture" })
      , testCase "--engine cbc and --time-budget are explicit" $ do
          opts <- parsed (inputOnlyArgs ++ ["--engine", "cbc", "--time-budget", "30"])
          oEngine opts @?= EngineCbcChoice
          oTimeBudget opts @?= Just 30
          oCbcCommand opts @?= "cbc"
          validateOpts opts @?= Right ()
      , testCase "the default engine is lp_solve" $ do
          oEngine defaultOpts @?= EngineLpSolveChoice
      , testCase "--assume-listed-slot-units is opt-in, documented and independent of transferable counts" $ do
          oAssumeListedSlotUnits defaultOpts @?= False
          opts <- parsed (inputOnlyArgs ++ ["--assume-listed-slot-units"])
          oAssumeListedSlotUnits opts @?= True
          oAssumeTransferable opts @?= False
          both <- parsed (inputOnlyArgs ++ ["--assume-transferable-counts"])
          oAssumeListedSlotUnits both @?= False
          assertBool "flag in help" ("--assume-listed-slot-units" `isInfixOf` usage)
          assertBool "help states what stays unverified" ("equivalency are not" `isInfixOf` usage)
          assertBool "help states the excluded figures" ("Never applied to variable" `isInfixOf` usage)
      , testCase "an unknown engine is rejected" $
          expectParseLeft "--engine must be lp-solve, cbc or highs" (parseOpts (inputOnlyArgs ++ ["--engine", "z3"]))
      , testCase "a non-positive time budget is rejected" $
          expectLeft "--time-budget" (validateOpts complete { oTimeBudget = Just 0 })
      ]
  , testGroup "clearances"
      [ testCase "--clear is repeatable and carries FromScenario provenance" $ do
          opts <- parsed (inputOnlyArgs ++
            [ "--clear", "THTR 2A prerequisite 1=the placement was met"
            , "--clear", "ENGL C1000 prerequisite 1=placement already satisfied"
            ])
          let clearances = clearancesFromOpts opts
          M.lookup (ClearanceKey "THTR 2A prerequisite 1") clearances
            @?= Just (FromScenario "cli-clearance:THTR 2A prerequisite 1" "the placement was met")
          M.lookup (ClearanceKey "ENGL C1000 prerequisite 1") clearances
            @?= Just (FromScenario "cli-clearance:ENGL C1000 prerequisite 1" "placement already satisfied")
          validateOpts opts @?= Right ()
      , testCase "--clear without a reason is rejected" $
          expectParseLeft "--clear needs 'KEY=WHY'" (parseOpts ["--clear", "THTR 2A prerequisite 1"])
      , testCase "a typo is rejected against the adapted RequiresClearance keys" $ do
          let key = ClearanceKey "THTR 2A prerequisite 1"
              facts = fixtureFacts [("X 1", key)]
          validateClearanceKeys facts [key] @?= Right ()
          expectLeft "THTR 2A prerequisite 2" (validateClearanceKeys facts [ClearanceKey "THTR 2A prerequisite 2"])
      , testCase "a valid key on a course outside the problem is rejected as unused" $ do
          let usedKey = ClearanceKey "X 1 prerequisite 1"
              unusedKey = ClearanceKey "Y 1 prerequisite 1"
              facts = fixtureFacts [("X 1", usedKey), ("Y 1", unusedKey)]
              problem = fixtureProblem (CourseId "X 1")
          unusedClearances facts problem [usedKey] @?= []
          unusedClearances facts problem [unusedKey] @?= [unusedKey]
      , testCase "clearance list names the course, key and clause" $ do
          let key = ClearanceKey "X 1 prerequisite 1"
              text = renderClearanceList (fixtureFacts [("X 1", key)])
          assertBool "course" ("X 1" `T.isInfixOf` text)
          assertBool "key" ("X 1 prerequisite 1" `T.isInfixOf` text)
          assertBool "clause" ("placement" `T.isInfixOf` text)
      ]
  , testGroup "programs"
      [ testCase "the program list is accessible and includes the bundled theatre program" $ do
          text <- listProgramsText "../data"
          assertBool "audit entry" ("audit" `T.isInfixOf` text)
          assertBool "theatre program" ("theatre-arts-ast" `T.isInfixOf` text)
      ]
  ]

fixtureInput :: Opts
fixtureInput = defaultOpts
  { oFixture = Just "test/fixtures/students/terrence-ngo-nearly-done"
  , oProgram = Just "film-television-electronic-media-ast"
  , oTerms = [HorizonTerm (TermId "2027W") Winter True]
  }

inputOnly :: Opts
inputOnly = fixtureInput

complete :: Opts
complete = inputOnly
  { oDegreeFloor = Just 90
  , oDegreeScopeText = Just "AS Transfer Degree - FH"
  , oQualifyingEarned = Just 79
  }

inputOnlyArgs :: [String]
inputOnlyArgs =
  [ "--fixture", "test/fixtures/students/terrence-ngo-nearly-done"
  , "--program", "film-television-electronic-media-ast"
  , "--term", "2027W:Winter:exact"
  , "--degree-floor", "90"
  , "--degree-scope", "AS Transfer Degree - FH"
  , "--qualifying-earned", "79"
  ]

parsed :: [String] -> IO Opts
parsed args = either (assertFailure . ("parse: " ++)) pure (parseOpts args)

expectLeft :: String -> Either String () -> Assertion
expectLeft needle result = case result of
  Left err -> assertBool ("expected " ++ show needle ++ " in " ++ show err) (needle `isInfixOf` err)
  Right () -> assertFailure ("expected a Left containing " ++ show needle)

expectParseLeft :: String -> Either String Opts -> Assertion
expectParseLeft needle result = case result of
  Left err -> assertBool ("expected " ++ show needle ++ " in " ++ show err) (needle `isInfixOf` err)
  Right _ -> assertFailure ("expected a parse error containing " ++ show needle)

fixtureFacts :: [(String, ClearanceKey)] -> CatalogFacts
fixtureFacts entries = CatalogFacts
  { cfUnits = M.empty
  , cfPrereqs = M.fromList
      [ (CourseId (T.pack course), [RequiresClearance key "placement reason" Nothing])
      | (course, key) <- entries
      ]
  , cfCoreqs = M.empty
  , cfExclusions = []
  , cfOfferings = []
  }

fixtureProblem :: CourseId -> Problem
fixtureProblem course = Problem
  { probTerms = [TermId "T1"]
  , probPlannable = S.singleton course
  , probHeld = M.empty
  , probSlotGrants = []
  , probAttemptedUnits = M.empty
  , probEarnedUnits = M.empty
  , probDegreeFloorUnits = M.empty
  , probSlotUnits = M.empty
  , probSlots = [slot]
  , probMutexGroups = []
  , probPrereqs = M.empty
  , probCoreqs = M.empty
  , probEnrollmentBars = M.empty
  , probOfferings = M.empty
  , probTermCaps = M.empty
  , probDegreeUnitFloor = Nothing
  , probAllowSlack = False
  , probModelKind = ExactModel
  , probAssumptions = []
  , probCommitted = []
  }
  where
    slot = RequirementSlot (SlotId "s") "s" Major (S.singleton course) (Just 1) Nothing False S.empty
      (FromSource "PlanCliSpec" "fixture")
