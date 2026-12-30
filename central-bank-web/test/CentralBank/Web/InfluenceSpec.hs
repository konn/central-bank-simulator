module CentralBank.Web.InfluenceSpec (test_influence) where

import Data.List (find)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase)

import CentralBank.Countries (following, trading)
import CentralBank.Economy (Outcome (..), Snapshot (..))
import CentralBank.Economy.Params (leaning)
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
      let between = 0.5 * (claim.standard + claim.mmt)
      [mmt, middle, standard] <- mapM (effect dial claim) [0, 0.7, 1]
      close claim claim.mmt mmt
      close claim claim.standard standard
      assertBool
        (show claim <> " but in between it is " <> show middle)
        ( abs (middle - between)
            <= 0.05 + 0.55 * abs (claim.standard - claim.mmt)
        )
    close claim told actual =
      assertBool
        (show claim <> " but the simulation says " <> show actual)
        (abs (actual - told) <= 0.05 + 0.1 * abs told)
    effect dial claim degree = do
      let raised action = turn dial (reading dial action + unitOf dial) action
      changed <-
        at degree claim.after (\cal now seen -> raised (steady cal now seen))
      plain <- at degree claim.after steady
      pure (measure claim.on changed - measure claim.on plain)

-- | The published statistics after some years of a strategy in an ordinary country that
-- trades, and whose people follow standard economics to some degree.
at :: Double -> Double -> Strategy -> IO Report
at degree years strategy =
  case play
    (following (leaning degree) (trading conventional))
    (Seed 0)
    strategy
    (years + 0.1) of
    Left problem -> assertFailure (show problem)
    Right outcomes ->
      maybe
        (assertFailure "the economy collapsed")
        (pure . publish)
        (find ((>= years - 1e-9) . (.time)) [x | Running x <- outcomes])
