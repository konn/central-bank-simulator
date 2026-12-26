module CentralBank.MarketsSpec (test_markets) where

import Test.Falsify (gen)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)
import Test.Tasty.HUnit (assertBool, testCase)

import CentralBank.Arbitrary
import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Random (Seed (..))
import CentralBank.Scenarios
import CentralBank.Simulation

test_markets :: TestTree
test_markets =
  testGroup
    "CentralBank.Markets"
    [ testProperty "the economy does not react to the prices of shares and land" $ do
        (params, cal) <- genCalibrated
        s <- gen (genNearbyState cal)
        inputs <- gen genInputs
        let blind = inputs{markets = usualMarkets}
        check "flows" (flows params cal inputs s == flows params cal blind s)
        check "slopes" (derivative params cal inputs s == derivative params cal blind s)
    , testCase "in quiet times prices stay where they are" $ do
        xs <- course conventional steady
        assertBool "usual" (all (\x -> abs (x.shares.price - 1) + abs (x.land.price - 1) < 1e-6) xs)
    , testCase "dear money makes shares and land cheaper" $ do
        dear <- final (rateSchedule (const 0.06))
        cheap <- final (rateSchedule (const 0.01))
        assertBool (show (dear, cheap)) (dear.shares.worth < cheap.shares.worth && dear.land.worth < cheap.land.worth)
    ]
  where
    course scenario strategy = case play scenario (Seed 0) strategy 3 of
      Left problem -> fail (show problem)
      Right outcomes -> pure [x.inputs.markets | Running x <- outcomes]
    final strategy = last <$> course conventional strategy
