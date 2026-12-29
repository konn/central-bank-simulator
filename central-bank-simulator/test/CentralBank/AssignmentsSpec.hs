module CentralBank.AssignmentsSpec (test_assignments) where

import Data.Either (isRight)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Word (Word64)
import Test.Falsify (gen)
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import CentralBank.Arbitrary
import CentralBank.Assignments
import CentralBank.Countries (Mandate (..), organising)
import CentralBank.Disturbance (SupplyShock (..))
import CentralBank.Economy (Outcome (..), Snapshot (..), unemployment, unrest)
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params
import CentralBank.Economy.State (State (..))
import CentralBank.Fiscal (unattached)
import CentralBank.Game
import CentralBank.Random (Seed (..))
import CentralBank.Report (Alarm (..), Report (..), publish)
import CentralBank.Scenarios (ruleOfThumb)
import CentralBank.Simulation
import CentralBank.Survey (Precision (..))

test_assignments :: TestTree
test_assignments =
  testGroup
    "CentralBank.Assignments"
    [ testProperty "every country on offer has a steady state" $ do
        what <- gen (Gen.elem (minBound :| [succ minBound .. maxBound]))
        seed <- gen (Gen.inRange (Range.inclusive (0, 1000000)))
        check "calibrated" (isRight (calibrate (assign what CentralBankOnly (Seed seed)).params))
    , testCase "the decisive trait of a country does not show in its name" $ do
        let across what f = [f (assign what CentralBankOnly (Seed n)) | n <- [1 .. 40]]
            both name hidden = assertBool name (or hidden && not (and hidden))
        both "interest" (across IndebtedState ((> 0.3) . (.params.workerBondShare)))
        both "defaults" (across BoomingFirms ((> 15) . (.params.defaultSensitivity)))
        both "shortage" (across ScarceResources (\x -> sum [s.ends - s.begins | s <- x.shocks] > 2))
    , testCase "a fitting policy wins more often than not" $
        for_ [minBound .. maxBound] $ \what -> do
          let wins = sum [prospects (const (wayOut what)) what n | n <- [1 .. 24]]
          assertBool (show (what, wins)) (wins > 12)
    , testCase "a crisis is serious on the first day, but not beyond hope" $
        for_ (filter inCrisis [minBound .. maxBound]) $ \what ->
          for_ [minBound .. maxBound] $ \mandate ->
            for_ [1 .. 4] $ \n -> do
              let chosen = Setup (assign what mandate (Seed n)) (Seed n) Terms Surveyed
              case begin chosen of
                Left problem -> assertFailure (show problem)
                Right g -> do
                  phase g @?= InMeeting Inaugural
                  (latestReport g).alarm @?= Warning
    , testCase "hardly any seed begins a crisis scenario without a crisis" $
        for_ (filter inCrisis [minBound .. maxBound]) $ \what -> do
          let unrestAtHandover n = do
                let world = assign what CentralBankOnly (Seed n)
                outcomes <- either (const Nothing) Just (play world (Seed n) (predecessor world) (fromIntegral world.priorYears))
                case reverse outcomes of
                  Running x : _ -> Just (unrest x)
                  _ -> Nothing
              levels = map unrestAtHandover [1 .. 40]
          assertBool (show (what, levels)) (length (filter (maybe False (>= 0.3)) levels) >= 36)
    , testCase "in a crisis, everything depends on a change of course" $ do
        let survivors strategy what = length (filter (survives strategy what) [1 .. 24])
        survivors predecessor CurrencyCrisis @?= 0
        assertBool "failing banks" (survivors predecessor FailingBanks <= 6)
        for_ (filter inCrisis [minBound .. maxBound]) $ \what -> do
          assertBool (show what) (survivors (const (wayOut what)) what > 12)
          assertBool (show what) (survivors predecessor what <= 16)
    ]

-- | A policy that suits the country.
wayOut :: Assignment -> Strategy
wayOut = \case
  CurrencyCrisis -> restoring
  RunawayInflation -> restoring
  _ -> ruleOfThumb

-- | Fight expected inflation at once, but not at any price, and buy back the foreign
-- reserves that were wasted.
restoring :: Strategy
restoring cal _ seen =
  Action
    { policy =
        neutralPolicy
          { policyRate = maybe neutralRate rate seen
          , emergencyLending = 1
          , intervention = if maybe False scarce seen then 0.03 else 0
          }
    , wishes = neutralFiscal cal
    , appeal = silent
    }
  where
    rate x =
      max (-0.01) . min 0.2 $
        neutralRate
          + 2.5 * (x.state.expectedInflation - inflationTarget)
          - max 0 (unemployment x - 0.06)
    scarce x = x.state.foreignReserves < 0.15 * x.flow.nominalOutput

-- | Whether the regime outlives ten years under the given successor.
survives :: (Scenario -> Strategy) -> Assignment -> Word64 -> Bool
survives strategy what = maybe False sound . decade strategy what
  where
    sound outcomes = null [() | Collapsed _ _ <- outcomes]

-- | The probability of serving two full terms: no defeat, and reappointed after both.
prospects :: (Scenario -> Strategy) -> Assignment -> Word64 -> Double
prospects strategy what n = case decade strategy what n of
  Just outcomes
    | null [() | Collapsed _ _ <- outcomes] ->
        product
          [ renewalChance unattached (publish x)
          | year <- [5, 10]
          , x : _ <- [[x | Running x <- outcomes, x.time >= year - 1e-6]]
          ]
  _ -> 0

-- | Ten years in office, after the years of the predecessor.
decade :: (Scenario -> Strategy) -> Assignment -> Word64 -> Maybe [Outcome]
decade strategy what n =
  either
    (const Nothing)
    Just
    (play world (Seed n) (succeeding world (strategy world)) years)
  where
    world = organising (assign what CentralBankOnly (Seed n))
    years = 10 + fromIntegral world.priorYears
