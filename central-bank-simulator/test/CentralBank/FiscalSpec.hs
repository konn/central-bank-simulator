module CentralBank.FiscalSpec (test_fiscal) where

import Data.Functor.Identity (runIdentity)
import Data.MonadicStreamFunction (embed)
import Test.Falsify (gen)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import CentralBank.Arbitrary
import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params
import CentralBank.Fiscal
import CentralBank.Random
import CentralBank.Scenarios (conventional)
import CentralBank.Simulation

test_fiscal :: TestTree
test_fiscal =
  testGroup
    "CentralBank.Fiscal"
    [ testProperty "a consolidated government does exactly what the player asks" $ do
        wanted <- gen genInputs
        check
          "wishes granted"
          (decisions ConsolidatedGovernment 1 wanted.fiscal == (wanted.fiscal <$ calmYears))
    , testProperty "an independent government ignores the player" $ do
        a <- gen genInputs
        b <- gen genInputs
        let independent = decisions (IndependentGovernment moderate) 1
        check "same decisions" (independent a.fiscal == independent b.fiscal)
    , testProperty "relief is never certain" $ do
        generosity <- gen (between 0 100)
        check "at most 90%" $
          all ((<= 0.9) . reliefProbability moderate{generosity}) (take 1 calmYears)
    , testCase "relief becomes likelier with unemployment, and unlikelier with inflation" $ do
        let chance adjust = map (reliefProbability moderate . adjust) (take 1 calmYears)
            slump x = x{flow = x.flow{employmentRate = 0.85}} :: Snapshot
            boom x = x{flow = x.flow{inflation = 0.05}} :: Snapshot
        assertBool "slump" (chance slump > chance id)
        assertBool "inflation" (chance boom < chance id)
    , testCase "in calm times relief is enacted in about one budget out of ten" $ do
        let started = sum [length (changes (decisions (IndependentGovernment moderate) seed anything)) | seed <- [1 .. 200]]
            budgets = 200 * 19 :: Double
            frequency = fromIntegral started / budgets
        assertBool (show frequency) (frequency > 0.07 && frequency < 0.13)
    , testCase "a government without generosity never enacts relief" $
        sum [length (changes (decisions (IndependentGovernment moderate{generosity = 0}) seed anything)) | seed <- [1 .. 20]]
          @?= 0
    ]
  where
    anything = FiscalInput 0 0 0 0 0
    decisions authority seed wanted =
      case calibrate baseline of
        Left problem -> error (show problem)
        Right cal ->
          runIdentity $
            embed
              (fiscal authority cal (streams (Seed seed)).budgetStream)
              (zip (Nothing : map Just calmYears) (wanted <$ calmYears))
    -- Moments at which the budget became more expensive.
    changes xs = [() | (x, y) <- zip xs (drop 1 xs), cost y > cost x + 1e-9]
    cost x = x.workerRelief + x.ownerRelief - x.taxRate

-- | Twenty uneventful years.
calmYears :: [Snapshot]
calmYears =
  [ x
  | Right outcomes <- [play conventional (Seed 0) steady 20]
  , Running x <- outcomes
  ]
