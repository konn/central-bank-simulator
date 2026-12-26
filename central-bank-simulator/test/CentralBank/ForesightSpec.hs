module CentralBank.ForesightSpec (test_foresight) where

import Data.Foldable (for_)
import Test.Falsify (gen)
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import CentralBank.Arbitrary
import CentralBank.Countries (following)
import CentralBank.Disturbance (SupplyShock (..))
import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params
import CentralBank.Foresight
import CentralBank.Random (Seed (..), Streams (..), streams)
import CentralBank.Scenarios
import CentralBank.Simulation

test_foresight :: TestTree
test_foresight =
  testGroup
    "CentralBank.Foresight"
    [ testProperty "in quiet times, everybody expects the usual" $ do
        (params, beliefs) <- genWorld
        for_ [minBound .. maxBound] $ \school -> do
          let x = opinionOf params (beliefs school) usualSight 1
          check (show x) (near 1e-12 x.inflationAhead inflationTarget)
          check (show x) (near 1e-12 x.rateAhead neutralRate)
          check (show x) (near 1e-12 x.gapAhead 0)
    , testProperty "high inflation divides them by what they believe in" $ do
        (params, beliefs) <- genWorld
        trustInPrices <- gen (between 0.2 1)
        recentInflation <- gen (between 0.05 0.12)
        let sight = usualSight{recentInflation, trustInPrices, currentRate = recentInflation + 0.01}
            expected school now = (opinionOf params (beliefs school) now 1).inflationAhead
        check "the promise calms" (expected Promise sight < expected Record sight)
        check
          "trust helps the promise"
          (expected Promise sight <= expected Promise sight{trustInPrices = 0.5 * trustInPrices})
        check
          "only one school minds the debt"
          ( expected Debt sight{additionalDebt = 0.5} > expected Debt sight
              && expected Record sight{additionalDebt = 0.5} == expected Record sight
          )
    , testProperty "attention goes to those who were right, but never all of it" $ do
        errors <- gen (Gen.list (Range.inclusive (3, 3)) (between 0 0.05))
        let shares = audiences errors
        check (show shares) (near 1e-12 (sum shares) 1)
        check (show shares) (all (>= 0.05 - 1e-12) shares)
        check
          (show (errors, shares))
          (and [s >= s' | (e, s) <- zip errors shares, (e', s') <- zip errors shares, e < e'])
    , testCase "nobody knows about a shortage before it begins" $ do
        let hit = conventional{shocks = [SupplyShock{begins = 3, ends = 5, capacityLoss = 0.1, costPush = 0.05}]}
        untold <- outlooks conventional
        told <- outlooks hit
        let before = takeWhile ((< 3) . fst)
        before told @?= before untold
        assertBool "but they notice it" (told /= untold)
    , testCase "without people who look ahead, there are no forecasts" $ do
        xs <- course (following (leaning 1){foresight = 0} conventional)
        assertBool "usual" (all ((== usualOutlook) . (.inputs.outlook)) xs)
    , testCase "the audience moves in the course of a crisis" $ do
        xs <- outlooks conventional{shocks = [SupplyShock{begins = 1, ends = 4, capacityLoss = 0.1, costPush = 0.1}]}
        let shares = [x.record.audience | (_, x) <- xs]
        assertBool (show (minimum shares, maximum shares)) (maximum shares - minimum shares > 0.2)
    ]
  where
    genWorld = do
      params <- gen genParams
      seed <- gen (Gen.inRange (Range.inclusive (0, 1000000)))
      pure (params, beliefsOf (streams (Seed seed)).beliefStream)
    outlooks scenario =
      map (\x -> (x.time, x.inputs.outlook))
        <$> course (following (leaning 1) scenario)
    course scenario = case play scenario (Seed 7) steady 6 of
      Right outcomes -> pure [x | Running x <- outcomes]
      Left problem -> assertFailure (show problem)
