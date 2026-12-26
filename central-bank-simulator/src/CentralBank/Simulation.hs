{-# LANGUAGE Arrows #-}
{-# LANGUAGE DeriveAnyClass #-}

-- | A whole game: the economy, the government, the world, and the player's decisions.
module CentralBank.Simulation
  ( Scenario (..)
  , baselineScenario
  , Action (..)
  , Strategy
  , steady
  , rateSchedule
  , simulate
  , play
  )
where

import Control.Arrow (returnA)
import Control.DeepSeq (NFData)
import Data.Functor.Identity (Identity (..))
import Data.MonadicStreamFunction (MSF, embed, feedback, mealy)
import GHC.Generics (Generic)

import CentralBank.Disturbance
import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params
import CentralBank.Economy.State (State (..))
import CentralBank.Fiscal
import CentralBank.Random

data Scenario = Scenario
  { params :: !Params
  , authority :: !Authority
  , regime :: !Regime
  , volatility :: !Volatility
  , shocks :: ![SupplyShock]
  , initialConfidence :: !Double
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

baselineScenario :: Scenario
baselineScenario =
  Scenario
    { params = baseline
    , authority = IndependentGovernment moderate
    , regime = Overthrowable
    , volatility = ordinary
    , shocks = []
    , initialConfidence = 0
    }

-- | What the player sets at each instant.
data Action = Action
  { policy :: !PolicyInput
  , wishes :: !FiscalInput
    -- ^ Only a 'ConsolidatedGovernment' listens to these.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

{- | The game as a signal function from the player's decisions to the true state.

A scenario, a seed, and a sequence of actions determine the run completely.
-}
simulate
  :: Scenario -> Seed -> Either CalibrationError (MSF Identity Action Outcome)
simulate scenario seed = game scenario seed <$> calibrate scenario.params

game :: Scenario -> Seed -> Calibration -> MSF Identity Action Outcome
game scenario seed cal = feedback Nothing $ proc (action, seen) -> do
  now <- clock -< ()
  decided <-
    fiscal scenario.authority cal gens.budgetStream -< (seen, action.wishes)
  disturbance <-
    disturbances timeStep scenario.volatility scenario.shocks gens -< now
  outcome <-
    economy scenario.regime scenario.params cal start
      -<
        Inputs{policy = action.policy, fiscal = decided, disturbance}
  returnA -< (outcome, Just (latest outcome))
  where
    gens = streams seed
    start = cal.initialState{confidence = scenario.initialConfidence}

latest :: Outcome -> Snapshot
latest (Running x) = x
latest (Collapsed _ x) = x

clock :: MSF Identity () Double
clock = mealy (\() n -> (fromIntegral n * timeStep, n + 1)) (0 :: Int)

{- | How a simulated player decides, given the time and the latest snapshot.

This sees the true state, so it is for experiments and tests only.
-}
type Strategy = Calibration -> Double -> Maybe Snapshot -> Action

-- | Keep every instrument at its neutral setting.
steady :: Strategy
steady cal _ _ = Action{policy = neutralPolicy, wishes = neutralFiscal cal}

-- | Run a strategy for some years, or until the economy collapses.
play
  :: Scenario -> Seed -> Strategy -> Double -> Either CalibrationError [Outcome]
play scenario seed strategy years = do
  cal <- calibrate scenario.params
  let loop = feedback Nothing $ proc ((), seen) -> do
        now <- clock -< ()
        outcome <- game scenario seed cal -< strategy cal now seen
        returnA -< (outcome, Just (latest outcome))
      ticks = round (years * fromIntegral stepsPerYear) + 1
  pure (untilCollapse (runIdentity (embed loop (replicate ticks ()))))

untilCollapse :: [Outcome] -> [Outcome]
untilCollapse =
  foldr (\x rest -> case x of Running _ -> x : rest; Collapsed _ _ -> [x]) []

-- | Follow a schedule for the policy rate and leave everything else neutral.
rateSchedule :: (Double -> Double) -> Strategy
rateSchedule rate cal now _ =
  Action
    { policy =
        PolicyInput{policyRate = rate now, bondShareTarget = normalBondShare}
    , wishes = neutralFiscal cal
    }
