module CentralBank.Economy.ParamsSpec (test_params) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)
import Test.Tasty.HUnit (assertBool, testCase)

import CentralBank.Arbitrary
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params
import CentralBank.Economy.State (State (..))

test_params :: TestTree
test_params =
  testGroup
    "CentralBank.Economy.Params"
    [ testProperty "the calibrated state grows at its balanced rate in every component" $ do
        (params, cal) <- genCalibrated
        let start = cal.initialState
            inputs = Inputs{policy = neutralPolicy, fiscal = neutralFiscal cal, disturbance = calm, outlook = usualOutlook, markets = usualMarkets, independence = 1, habits = unshaped}
            slope = derivative params cal inputs start
            -- Trust starts below its steady state on purpose.
            settled x = x{priceTrust = 0, jobTrust = 0, financeTrust = 0}
            residual = (\d g x -> d - g * x) <$> settled slope <*> balancedGrowth <*> settled start
        check (show residual) (all ((< 1e-12) . abs) residual)
    , testCase "impossible balance sheets are rejected"
        $ assertBool "firm debt of ten times GDP"
        $ either (const True) (const False) (calibrate baseline{initialFirmDebt = 10})
    ]

-- | The growth rate that each component has on the balanced-growth path.
balancedGrowth :: State Double
balancedGrowth =
  (pure nominalGrowth)
    { capital = realGrowth
    , productivity = productivityGrowth
    , labourForce = labourGrowth
    , wage = productivityGrowth + inflationTarget
    , priceLevel = inflationTarget
    , exchangeRate = 0
    , foreignPrices = inflationTarget
    , averageBondRate = 0
    , expectedPolicyRate = 0
    , expectedInflation = 0
    , confidence = 0
    }
