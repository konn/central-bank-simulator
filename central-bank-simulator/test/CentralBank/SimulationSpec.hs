module CentralBank.SimulationSpec (test_simulation) where

import Test.Falsify (Property, discard, gen)
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)

import CentralBank.Arbitrary
import CentralBank.Economy
import CentralBank.Economy.Dynamics
  ( Flows (..)
  , PolicyInput (..)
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
            worst f = maximum (map (abs . f) seen)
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
    , testProperty "sensible governance never ends in defeat where the policy rate works" $ do
        drawn <- gen genParams
        investmentRateSensitivity <- gen (between 0.12 0.3)
        consumptionRateSensitivity <- gen (between 0.1 0.4)
        let params = drawn{investmentRateSensitivity, consumptionRateSensitivity}
        seed <- anySeed
        case play baselineScenario{params} seed attentive 30 of
          Left _ -> discard
          Right outcomes -> check "survives" (null [why | Collapsed why _ <- outcomes])
    ]

{- | The rule of thumb, but with an eye on the banks: no high rates while they refuse to
lend and people lose their jobs. The bare rule loses about one country in two thousand
within thirty years, because it fights the inflation of the past boom until the credit
crunch has done its damage.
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
