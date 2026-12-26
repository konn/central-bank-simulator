module CentralBank.SimulationSpec (test_simulation) where

import Test.Falsify (Property, discard, gen)
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)

import CentralBank.Arbitrary
import CentralBank.Economy
import CentralBank.Economy.State (isFinite)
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
    , testProperty "sensible governance of an ordinary country never ends in defeat" $ do
        params <- gen genParams
        seed <- anySeed
        case play baselineScenario{params} seed ruleOfThumb 30 of
          Left _ -> discard
          Right outcomes -> check "survives" (null [why | Collapsed why _ <- outcomes])
    ]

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
