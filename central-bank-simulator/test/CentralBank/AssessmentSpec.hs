module CentralBank.AssessmentSpec (test_assessment) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import CentralBank.Assessment
import CentralBank.Economy (Outcome (..))
import CentralBank.Random (Seed (..))
import CentralBank.Report (Alarm (..), Report (..), publish)
import CentralBank.Scenarios
import CentralBank.Simulation

test_assessment :: TestTree
test_assessment =
  testGroup
    "CentralBank.Assessment"
    [ testCase "an undisturbed economy is governed well, and fairness stays as it was" $ do
        xs <- period conventional 0.03
        map (.grade) (assess xs) @?= [Excellent, Excellent, Excellent, Good]
    , testCase "each field has its own failures" $ do
        xs <- period conventional 0.03
        let graded f = map (.grade) (assess (fmap f xs))
        graded (\x -> x{inflation = 0.07}) @?= [Poor, Excellent, Excellent, Good]
        graded (\x -> x{unemployment = 0.12}) @?= [Excellent, Poor, Excellent, Good]
        graded (\x -> x{creditSupply = 0.5}) @?= [Excellent, Excellent, Poor, Good]
        graded (\x -> x{debtAlarm = Warning}) @?= [Excellent, Excellent, Poor, Good]
        graded (\x -> x{workerIncomeShare = x.workerIncomeShare - 0.02 * x.time}) @?= [Excellent, Excellent, Excellent, Poor]
    , testCase "high rates are least fair where the owners earn the interest" $ do
        concentrated <- period concentratedWealth 0.07
        shared <- period sharedWealth 0.07
        let gain xs = [m.evidence | m <- assess xs, m.field == Fairness]
        compare (gain concentrated) (gain shared) @?= LT
    ]

-- | Five years with a constant policy rate, newest first.
period :: Scenario -> Double -> IO (NonEmpty Report)
period scenario rate =
  case play scenario (Seed 0) (rateSchedule (const rate)) 5 of
    Left problem -> assertFailure (show problem)
    Right outcomes ->
      maybe (assertFailure "nothing happened") pure . NonEmpty.nonEmpty $
        reverse [publish x | Running x <- outcomes]
