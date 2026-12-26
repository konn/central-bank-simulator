module CentralBank.SimulationSpec (test_simulation) where

import Test.Falsify (Property, discard, gen)
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)
import Test.Tasty.HUnit (assertBool, testCase)

import CentralBank.Arbitrary
import CentralBank.Economy
import CentralBank.Economy.Dynamics
  ( Flows (..)
  , PolicyInput (..)
  , neutralFiscal
  , neutralPolicy
  )
import CentralBank.Economy.Params (Params (..))
import CentralBank.Economy.State (State (..), isFinite)
import CentralBank.Random (Seed (..))
import CentralBank.Scenarios
import CentralBank.Simulation

test_simulation :: TestTree
test_simulation =
  testGroup
    "CentralBank.Simulation"
    [ testProperty "whatever happens, the books balance and the numbers stay finite" $ do
        outcomes <- anyGame
        let seen = map observed outcomes
            -- In the instant in which an economy breaks down, intermediate values can be
            -- millions of times GDP, so rounding errors have no meaningful bound there.
            orderly = [observed o | o <- outcomes, not (brokenDown o)]
            brokenDown = \case
              Collapsed (BrokenDown _) _ -> True
              _ -> False
            worst f = maximum (0 : map (abs . f) orderly)
        check ("balance sheet: " <> show (worst balanceSheetError)) (worst balanceSheetError < 1e-9)
        check ("sectors: " <> show (worst sectoralBalanceError)) (worst sectoralBalanceError < 1e-9)
        check "finite" (all (all isFinite . (.state)) seen)
    , testProperty "the same scenario, seed and decisions give the same run" $ do
        scenario <- gen genScenario
        seed <- anySeed
        strategy <- halfYearly <$> gen genMoves
        check "identical" (play scenario seed strategy 5 == play scenario seed strategy 5)
    , testProperty "nobody sells more foreign money than there is" $ do
        xs <- map observed <$> anyGame
        check "reserves" (all ((>= 0) . (.state.foreignReserves)) xs)
    , testCase "negative rates ruin the banks in the end, but not if they stop in time" $ do
        let slump = conventional{initialConfidence = -0.6}
            deep cal _ _ =
              Action
                { policy = neutralPolicy{policyRate = -0.02, bondShareTarget = 0.9}
                , wishes = neutralFiscal cal
                , appeal = silent
                }
            timely cal now seen
              | maybe True ((> 0.09) . capitalAdequacy) seen = deep cal now seen
              | otherwise =
                  let usual = deep cal now seen
                   in Action{policy = neutralPolicy{policyRate = 0, bondShareTarget = 0.9}, wishes = usual.wishes, appeal = silent}
            credit strategy =
              either
                (const [])
                (map (.flow.creditSupply) . (\xs -> [x | Running x <- xs]))
                (play slump (Seed 0) strategy 4)
        assertBool "it runs" (not (null (credit deep)))
        assertBool "ruined" (last (credit deep) < 0.6)
        assertBool "spared" (minimum (credit timely) > 0.99)
      -- A default is a defeat like an overthrow. The other breakdowns end calculations.
    , testProperty "sensible governance may lose, but the economy never breaks down" $ do
        drawn <- gen genParams
        investmentRateSensitivity <- gen (between 0.12 0.3)
        consumptionRateSensitivity <- gen (between 0.1 0.4)
        let params = drawn{investmentRateSensitivity, consumptionRateSensitivity}
        seed <- anySeed
        case play baselineScenario{params} seed attentive 30 of
          Left _ -> discard
          Right outcomes -> check "sound" (null [why | Collapsed (BrokenDown why) _ <- outcomes, why /= DebtRepudiated])
    ]

{- | The rule of thumb, but with an eye on the banks: no high rates while they refuse to
lend and people lose their jobs. The bare rule fights the inflation of the past boom until
the credit crunch has done its damage.
-}
attentive :: Strategy
attentive cal now seen =
  Action
    { policy =
        neutralPolicy
          { policyRate = if crunch then 0 else rule.policy.policyRate
          , emergencyLending = 1
          }
    , wishes = rule.wishes
    , appeal = rule.appeal
    }
  where
    rule = ruleOfThumb cal now seen
    crunch =
      maybe
        False
        (\x -> x.flow.creditSupply < 0.95 && unemployment x > 0.06)
        seen

anySeed :: Property Seed
anySeed = Seed <$> gen (Gen.inRange (Range.inclusive (0, 1000000)))

anyGame :: Property [Outcome]
anyGame = do
  scenario <- gen genScenario
  seed <- anySeed
  strategy <- halfYearly <$> gen genMoves
  either (const discard) pure (play scenario seed strategy 20)

observed :: Outcome -> Snapshot
observed (Running x) = x
observed (Collapsed _ x) = x
