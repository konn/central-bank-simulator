module CentralBank.Web.InfluenceSpec (test_influence) where

import Data.List (find)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase)

import CentralBank.Countries (trading)
import CentralBank.Economy (Outcome (..), Snapshot (..))
import CentralBank.Random (Seed (..))
import CentralBank.Report (Report, publish)
import CentralBank.Scenarios (conventional)
import CentralBank.Simulation
import CentralBank.Web.Dial
import CentralBank.Web.Influence
import CentralBank.Web.Statistic

test_influence :: TestTree
test_influence =
  testGroup
    "CentralBank.Web.Influence"
    [ testCase (show dial <> " does what the guide says") $
        mapM_ (compareWith dial) (influences dial)
    | dial <- [minBound .. maxBound]
    ]
  where
    compareWith dial claim = do
      let raised action = turn dial (reading dial action + unitOf dial) action
      changed <- at claim.after (\cal now seen -> raised (steady cal now seen))
      usual <- at claim.after steady
      let actual = measure claim.on changed - measure claim.on usual
      assertBool
        (show claim <> " but the simulation says " <> show actual)
        (abs (actual - claim.change) <= 0.05 + 0.1 * abs claim.change)

-- | The published statistics after some years of a strategy in an ordinary country that
-- trades.
at :: Double -> Strategy -> IO Report
at years strategy =
  case play (trading conventional) (Seed 0) strategy (years + 0.1) of
    Left problem -> assertFailure (show problem)
    Right outcomes ->
      maybe
        (assertFailure "the economy collapsed")
        (pure . publish)
        (find ((>= years - 1e-9) . (.time)) [x | Running x <- outcomes])
