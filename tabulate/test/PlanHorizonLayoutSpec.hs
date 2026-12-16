{-# LANGUAGE OverloadedStrings #-}
-- | Plan.Horizon: which snapshot each quarter of a horizon stands on, with and without projection.
module PlanHorizonLayoutSpec (planHorizonLayoutTests) where

import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import Plan.Adapt (SnapshotUse (..))
import Plan.Facts
import Plan.Horizon
import Plan.Scenario (OfferingProjection (..), SeasonProjection (..))

-- | What a deployment holds: one old fall, and the coming winter and spring. No summer of any year.
bundled :: [TermId]
bundled = map TermId ["2025F", "2027W", "2027S"]

layout :: HorizonMode -> [TermId] -> T.Text -> Int -> Either HorizonError [HorizonQuarter]
layout mode snapshots start count = case parseTermCode start of
  Nothing -> error ("not a term code: " ++ T.unpack start)
  Just quarter -> layoutHorizon mode snapshots quarter count

planHorizonLayoutTests :: TestTree
planHorizonLayoutTests = testGroup "horizon layout over published snapshots"
  [ testCase "term codes: summer is M or U, and anything else is not a quarter" $ do
      parseTermCode "2027W" @?= Just (2027, Winter)
      fmap termCode (parseTermCode "2027U") @?= Just "2027M"
      parseTermCode "27W" @?= Nothing
      parseTermCode "2027X" @?= Nothing
      map termCode (take 5 (iterate nextQuarter (2027, Winter))) @?= ["2027W", "2027S", "2027M", "2027F", "2028W"]
  , testCase "published only: quarters with their own snapshot are exact and nothing is projected" $ do
      quarters <- either (assertFailure . show) pure (layout PublishedOnly bundled "2027W" 2)
      map hqBasis quarters @?= [PublishedSnapshot, PublishedSnapshot]
      horizonProjection quarters @?= ExactSchedulesOnly
      horizonSnapshots quarters @?= [(TermId "2027W", Winter, UseExact), (TermId "2027S", Spring, UseExact)]
  , testCase "published only: a longer horizon is refused, naming each quarter that has no snapshot" $ do
      let refused = layout PublishedOnly bundled "2027W" 4
      refused @?= Left (NotOnePublishedSnapshot [TermId "2027M", TermId "2027F"])
      assertBool "the message names them"
        (either (T.isInfixOf "2027M, 2027F" . renderHorizonError) (const False) refused)
  , testCase "projection: each unpublished quarter names the earlier snapshot of its season, or that none exists" $ do
      quarters <- either (assertFailure . show) pure (layout ProjectUnpublished bundled "2027W" 8)
      map (\q -> (hqTerm q, hqBasis q)) quarters @?=
        [ (TermId "2027W", PublishedSnapshot), (TermId "2027S", PublishedSnapshot)
        , (TermId "2027M", NoSeasonSnapshot), (TermId "2027F", ProjectedFrom (TermId "2025F"))
        , (TermId "2028W", ProjectedFrom (TermId "2027W")), (TermId "2028S", ProjectedFrom (TermId "2027S"))
        , (TermId "2028M", NoSeasonSnapshot), (TermId "2028F", ProjectedFrom (TermId "2025F")) ]
      horizonProjection quarters @?= ProjectBySeason (M.fromList
        [ (Winter, ProjectFrom (TermId "2027W")), (Spring, ProjectFrom (TermId "2027S"))
        , (Summer, NothingOffered), (Fall, ProjectFrom (TermId "2025F")) ])
      assertBool "a projected quarter is described as one"
        (T.isInfixOf "projected: the course list of 2025F" (renderQuarter (quarters !! 3)))
  , testCase "projection: a snapshot that is both a published quarter and a source is loaded in both roles" $ do
      quarters <- either (assertFailure . show) pure (layout ProjectUnpublished bundled "2027W" 5)
      horizonSnapshots quarters @?=
        [ (TermId "2027W", Winter, UseExact), (TermId "2027S", Spring, UseExact)
        , (TermId "2025F", Fall, UseHistorical), (TermId "2027W", Winter, UseHistorical) ]
  , testCase "a later year's snapshot never stands in for an earlier quarter" $ do
      layout PublishedOnly bundled "2025F" 2 @?= Left (NotOnePublishedSnapshot [TermId "2026W"])
      layout ProjectUnpublished bundled "2025F" 2
        @?= Left (ProjectionSourceNotEarlier (TermId "2026W") (TermId "2027W"))
  , testCase "two snapshots of one quarter are ambiguous in either mode" $ do
      let twoSummers = map TermId ["2027S", "2027M", "2027U"]
      layout PublishedOnly twoSummers "2027S" 2 @?= Left (NotOnePublishedSnapshot [TermId "2027M"])
      layout ProjectUnpublished twoSummers "2027S" 2 @?= Left (NotOnePublishedSnapshot [TermId "2027M"])
  , testCase "snapshots group into runs of consecutive quarters, so an old one stands visibly apart" $ do
      publishedRuns bundled @?= [[TermId "2025F"], [TermId "2027W", TermId "2027S"]]
      publishedRuns (map TermId ["2027W", "2026F", "notes", "2027S"]) @?= [map TermId ["2026F", "2027W", "2027S"]]
  , testCase "a horizon needs at least one quarter" $
      layout ProjectUnpublished bundled "2027W" 0 @?= Left NoQuartersRequested
  ]
