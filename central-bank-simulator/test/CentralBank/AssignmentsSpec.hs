module CentralBank.AssignmentsSpec (test_assignments) where

import Data.Either (isRight)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Falsify (gen)
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase)

import CentralBank.Arbitrary
import CentralBank.Assignments
import CentralBank.Countries (Mandate (..))
import CentralBank.Disturbance (SupplyShock (..))
import CentralBank.Economy (Outcome (..))
import CentralBank.Economy.Params
import CentralBank.Random (Seed (..))
import CentralBank.Scenarios (ruleOfThumb)
import CentralBank.Simulation

test_assignments :: TestTree
test_assignments =
  testGroup
    "CentralBank.Assignments"
    [ testProperty "every country on offer has a steady state" $ do
        what <- gen (Gen.elem (minBound :| [succ minBound .. maxBound]))
        seed <- gen (Gen.inRange (Range.inclusive (0, 1000000)))
        check "calibrated" (isRight (calibrate (assign what CentralBankOnly (Seed seed)).params))
    , testCase "the decisive trait of a country does not show in its name" $ do
        let across what f = [f (assign what CentralBankOnly (Seed n)) | n <- [1 .. 40]]
            both name hidden = assertBool name (or hidden && not (and hidden))
        both "interest" (across IndebtedState ((> 0.3) . (.params.workerBondShare)))
        both "defaults" (across BoomingFirms ((> 15) . (.params.defaultSensitivity)))
        both "shortage" (across ScarceResources (\x -> sum [s.ends - s.begins | s <- x.shocks] > 2))
    , testCase "sensible governance copes with every assignment" $
        for_ [minBound .. maxBound] $ \what ->
          for_ [1 .. 12] $ \n ->
            case play (assign what CentralBankOnly (Seed n)) (Seed n) ruleOfThumb 13 of
              Left problem -> assertFailure (show problem)
              Right outcomes -> assertBool (show (what, n)) (null [() | Collapsed _ _ <- outcomes])
    ]
