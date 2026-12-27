module CentralBank.Economy.DynamicsSpec (test_dynamics) where

import Data.Maybe (isNothing)
import Test.Falsify (gen)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)

import CentralBank.Arbitrary
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params (Calibration (..), Params (..))
import CentralBank.Economy.State (State (..))

test_dynamics :: TestTree
test_dynamics =
  testGroup
    "CentralBank.Economy.Dynamics"
    [ testProperty "solveDemand returns a fixed point of the demand equation" $ do
        autonomous <- gen (between 0.3 2)
        scale <- gen (between 0 5)
        intercept <- gen (between (-0.1) 0.2)
        slope <- gen (between 0 0.05)
        interestDrag <- gen (between (-0.02) 0.05)
        let z = solveDemand Demand{..}
            investment = scale * max 0 (intercept + slope * z - interestDrag / z)
        check (show (z, autonomous + investment)) (near 1e-9 z (autonomous + investment))
        check "demand covers at least its autonomous part" (z >= autonomous)
    , testProperty "bank assets and liabilities change by the same amount, in any state" $ do
        (params, cal) <- genCalibrated
        s <- gen (genNearbyState cal)
        inputs <- gen genInputs
        let d = derivative params cal inputs s
            assets =
              d.firmDebt
                + (d.publicDebt - d.workerBonds - d.ownerBonds)
                + d.reserveMoney
                - d.ownerCash
            -- Emergency loans add as much to the reserves as to the liabilities.
            liabilities = d.workerDeposits + d.ownerDeposits + d.foreignDeposits + d.bankEquity
        check (show (assets, liabilities)) (near 1e-12 assets liabilities)
    , testProperty "public borrowing equals the net lending of everybody else, in any state" $ do
        (params, cal) <- genCalibrated
        s <- gen (genNearbyState cal)
        inputs <- gen genInputs
        let f = flows params cal inputs s
            households =
              f.workerNetIncome
                + f.ownerNetIncome
                - s.priceLevel * (f.workerConsumption + f.ownerConsumption)
            firms = f.firmProfit + f.investmentGrants - f.firmDividend - s.priceLevel * f.realInvestment
            banks = f.bankProfit + f.defaults - f.bankDividend + f.capitalInjection
        check
          (show (f.debtIssue, households, firms, banks, f.currentAccount))
          (near 1e-12 f.debtIssue (households + firms + banks - f.currentAccount))
    , testProperty "output is fully used and never exceeds capacity" $ do
        (params, cal) <- genCalibrated
        s <- gen (genNearbyState cal)
        inputs <- gen genInputs
        let f = flows params cal inputs s
            uses = f.workerConsumption + f.ownerConsumption + f.realInvestment + f.realPurchases + f.realExports - f.realImports
        check (show (f.realOutput, uses)) (near 1e-12 f.realOutput uses)
        check "within capacity" (f.realOutput <= f.realCapacity)
    , testProperty "buying foreign money weakens the currency, and higher rates strengthen it" $ do
        (params, cal) <- genCalibrated
        s <- gen (genNearbyState cal)
        Inputs{policy, fiscal, disturbance, outlook, markets, independence, habits} <- gen genInputs
        let growth rate amount =
              ( flows
                  params
                  cal
                  Inputs
                    { policy = policy{policyRate = rate, intervention = amount}
                    , fiscal
                    , disturbance
                    , outlook
                    , markets
                    , independence
                    , habits
                    }
                  s
              ).exchangeRateGrowth
        check "rate" (growth 0.05 0 < growth 0.03 0)
        check "purchases" ((growth 0.03 0.02 > growth 0.03 0) == (params.openness > 0))
    , testProperty "a weaker currency sells more abroad and buys less there" $ do
        (params, cal) <- genCalibrated
        inputs <- gen genInputs
        s <- gen (genNearbyState cal)
        let now = flows params cal inputs s
            weaker = flows params cal inputs s{exchangeRate = 1.1 * s.exchangeRate}
            share f = (f.realExports - f.realImports) / f.realOutput
        check (show (share now, share weaker)) (params.openness <= 0 || share weaker > share now)
    , testProperty "resolving banks moves losses to deposits and restores lending" $ do
        (_, cal) <- genCalibrated
        ratio <- gen (between (-0.1) 0.1)
        let s = cal.initialState{bankEquity = ratio * cal.initialState.firmDebt}
        case resolveBanks s of
          Nothing -> check "only healthy banks are left alone" (ratio > 0.02)
          Just t -> do
            check "only failed banks are resolved" (ratio <= 0.02)
            check
              "equity gained equals deposits lost"
              (near 1e-12 (t.bankEquity - s.bankEquity) (s.ownerDeposits - t.ownerDeposits))
            check "one resolution is enough" (isNothing (resolveBanks t))
    ]
