-- | Generators shared by the test modules.
module CentralBank.Arbitrary
  ( between
  , genParams
  , genCalibrated
  , genNearbyState
  , genInputs
  , genScenario
  , genTemperament
  , genMoves
  , halfYearly
  , appealing
  , check
  , near
  )
where

import Control.Monad (replicateM, unless)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Falsify (Gen, Property, discard, gen, testFailed)
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Range qualified as Range

import CentralBank.Disturbance
import CentralBank.Economy (Regime (..))
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params
import CentralBank.Economy.State (State (..))
import CentralBank.Fiscal (Authority (..), Temperament (..))
import CentralBank.Simulation

-- | A number in the given closed interval, on a grid of a thousand steps.
between :: Double -> Double -> Gen Double
between lo hi = scaled <$> Gen.inRange (Range.inclusive (0 :: Int, 1000))
  where
    scaled n = lo + (hi - lo) * fromIntegral n / 1000

genParams :: Gen Params
genParams = do
  investmentRateSensitivity <- between 0.05 0.3
  consumptionRateSensitivity <- between 0 0.4
  investmentProfitSensitivity <- between 0.08 0.15
  investmentUtilisationSensitivity <- between 0.03 0.08
  investmentConfidenceSensitivity <- between 0.005 0.025
  confidenceProfitWeight <- between 0.3 1.2
  confidenceUtilisationWeight <- between 0.3 1.2
  confidenceDebtWeight <- between 0.5 1.5
  confidenceLag <- between 1 3
  speculation <- between 0.02 0.1
  defaultSensitivity <- between 10 22
  workerWealthSpending <- between 0.02 0.05
  ownerWealthSpending <- between 0.02 0.05
  socialFragility <- between 0.4 1.2
  initialPublicDebt <- between 0.3 2
  initialFirmDebt <- between 0.4 1.8
  workerBondShare <- between 0 0.6
  workerDepositShare <- between 0.2 0.6
  openness <- Gen.choose (pure 0) (between 0.05 0.35)
  initialForeignReserves <-
    if openness > 0 then between 0.02 0.3 else pure 0
  currencyFragility <- between 0.5 1.5
  doctrine <-
    Doctrine
      <$> between 0 1
      <*> between 0 1
      <*> between 0 1
      <*> between 0 1
      <*> between 0 1
  pure Params{..}

-- | Coefficients that admit a steady state, together with that steady state.
genCalibrated :: Property (Params, Calibration)
genCalibrated = do
  params <- gen genParams
  either (const discard) (pure . (,) params) (calibrate params)

{- | A state in which every quantity is off its steady-state value by up to 30%, and
those that are zero in the steady state take any admissible value.
-}
genNearbyState :: Calibration -> Gen (State Double)
genNearbyState cal = do
  s <- traverse (\x -> (x *) <$> between 0.7 1.3) cal.initialState
  confidence <- between (-0.9) 0.9
  publicStake <- between 0 0.05
  ownerCash <- between 0 0.3
  financeUnrest <- between 0 0.3
  priceUnrest <- between 0 0.3
  jobUnrest <- between 0 0.3
  doubt <- between 0 0.3
  foreseenTaxes <- between (-0.1) 0.1
  pure
    s
      { confidence
      , publicStake
      , ownerCash
      , financeUnrest
      , priceUnrest
      , jobUnrest
      , doubt
      , foreseenTaxes
      }

genInputs :: Gen Inputs
genInputs = do
  policy <-
    PolicyInput
      <$> between (-0.02) 0.15
      <*> between 0 1
      <*> between 0 1
      <*> between 0.08 0.16
      <*> between 0 1
      <*> between (-0.05) 0.05
  fiscal <-
    FiscalInput
      <$> between 0.1 0.3
      <*> between 0.1 0.4
      <*> between 0 0.03
      <*> between 0 0.03
      <*> between 0 4
      <*> between (-0.1) 0.15
      <*> between 0 1
  disturbance <-
    Disturbance
      <$> between 0 0.2
      <*> between 0 0.1
      <*> between (-0.03) 0.03
      <*> between (-0.01) 0.01
      <*> between (-0.02) 0.02
      <*> between 0 0.4
      <*> between (-0.2) 0.3
      <*> between (-0.3) 0.3
      <*> between (-0.02) 0.04
      <*> between (-2) 1.5
      <*> between (-0.5) 0.5
      <*> between 0 0.03
  outlook <- Outlook <$> genOpinion <*> genOpinion <*> genOpinion
  let quote = Quote <$> between 0.2 5 <*> between 0.2 5
  markets <-
    Markets
      <$> quote
      <*> quote
      <*> Gen.choose (pure Nothing) (Just <$> between 0 9)
  independence <- between 0 1
  habits <-
    Habits
      <$> between (-1) 1
      <*> between (-1) 1
      <*> between (-1) 1
      <*> between (-1) 1
  pure Inputs{..}

genOpinion :: Gen Opinion
genOpinion =
  Opinion (1 / 3)
    <$> between (-0.1) 0.4
    <*> between (-0.02) 0.2
    <*> between (-0.15) 0.15

-- | Any country under any kind of government, possibly hit by a severe shortage.
genScenario :: Gen Scenario
genScenario = do
  params <- genParams
  regime <- Gen.elem (Overthrowable :| [Unshakeable])
  authority <-
    Gen.oneof
      ( pure ConsolidatedGovernment
          :| [ IndependentGovernment <$> genTemperament
             , PersuadableGovernment <$> genTemperament
             , BargainingGovernment <$> genTemperament
             ]
      )
  begins <- between 0 10
  lasts <- between 0 4
  capacityLoss <- between 0 0.2
  costPush <- between 0 0.1
  initialConfidence <- between (-0.5) 0.5
  priorYears <- Gen.inRange (Range.inclusive (0, 3))
  kind <-
    Gen.elem
      ( minBound
          :| filter (`notElem` [Mania, BubbleBurst]) [succ minBound .. maxBound]
      )
  -- As in a real game, no run on the banks under the predecessor.
  strikes <- between (if kind == BankRumour then 0 else -3) 10
  severity <- between 0 1.5
  politicalTurnover <- between 0 5
  learning <- Gen.elem (False :| [True])
  honeymoon <- Gen.elem (False :| [True])
  debatable <- Gen.elem (False :| [True])
  gossiping <- Gen.elem (False :| [True])
  organised <- Gen.elem (False :| [True])
  blunder <-
    Gen.choose
      (pure Nothing)
      ( Just
          <$> ( Blunder
                  <$> between (-3) 0
                  <*> between 0 0.1
                  <*> between 0.15 0.25
                  <*> between (-0.05) 0.05
              )
      )
  pure
    Scenario
      { volatility = ordinary{politicalTurnover}
      , shocks = [SupplyShock{ends = begins + lasts, ..}]
      , incidents = [Incident{kind, begins = strikes, severity}]
      , ..
      }

genTemperament :: Gen Temperament
genTemperament = do
  austerity <- between 0 0.5
  austerityBegins <- between 0 5
  targetDeficit <- between (-0.05) 0.1
  generosity <- between 0 3
  cashPreference <- between 0 1
  rescueZeal <- between 0 4
  spendingGoal <- Gen.choose (pure Nothing) (Just <$> between 0.15 0.28)
  pure Temperament{..}

-- | Twenty years of random settings, two a year.
genMoves :: Gen [Inputs]
genMoves = replicateM 41 genInputs

-- | Ask the government for what a consolidated one would do.
appealing :: FiscalInput -> Appeal
appealing x =
  Appeal (Just x.spendingShare) (Just x.taxRate) (Just x.bankSupport) False

-- | Move on to the next setting every half year, and keep the last one.
halfYearly :: [Inputs] -> Strategy
halfYearly moves cal now _ =
  case drop (floor (2 * now)) moves of
    move : _ ->
      Action
        { policy = move.policy
        , wishes = move.fiscal
        , appeal = appealing move.fiscal
        }
    [] -> steady cal now Nothing

-- | Fail with an explanation unless the condition holds.
check :: String -> Bool -> Property ()
check explanation ok = unless ok (testFailed explanation)

near :: Double -> Double -> Double -> Bool
near tolerance x y = abs (x - y) <= tolerance * max 1 (max (abs x) (abs y))
