{-# LANGUAGE Arrows #-}
{-# LANGUAGE DeriveAnyClass #-}

-- | A whole game: the economy, the government, the world, and the player's decisions.
module CentralBank.Simulation
  ( Scenario (..)
  , baselineScenario
  , Action (..)
  , Appeal (..)
  , silent
  , Strategy
  , steady
  , rateSchedule
  , World (..)
  , simulate
  , incidentsOf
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
  , incidents :: ![Incident]
    -- ^ Certain to happen, in chronological order. Random ones come on top.
  , priorYears :: !Int
    -- ^ How long the simulation runs before time zero, when the player takes office.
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
    , incidents = []
    , priorYears = 0
    , initialConfidence = 0
    }

-- | What the player sets at each instant.
data Action = Action
  { policy :: !PolicyInput
  , wishes :: !FiscalInput
    -- ^ Only a 'ConsolidatedGovernment' listens to these.
  , appeal :: !Appeal
    -- ^ Only a 'PersuadableGovernment' listens to this.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

-- | What there is to know at one instant.
data World = World
  { outcome :: !Outcome
  , rulers :: !(Maybe Party)
    -- ^ 'Nothing' if the player is the government.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

{- | The game as a signal function from the player's decisions to the true state.

A scenario, a seed, and a sequence of actions determine the run completely.
-}
simulate
  :: Scenario -> Seed -> Either CalibrationError (MSF Identity Action World)
simulate scenario seed = game scenario seed <$> calibrate scenario.params

{- | Everything that will happen in a run, in chronological order. May be endless.

The predecessor would do nothing about a run on the banks, and could leave a ruined
country behind. So there are no rumours about banks before the player takes office.
-}
incidentsOf :: Scenario -> Seed -> [Incident]
incidentsOf scenario seed = merge scenario.incidents surprises
  where
    surprises =
      filter (\x -> x.kind /= BankRumour || x.begins >= 0) $
        randomIncidents
          scenario.volatility.incidentsPerYear
          (fromIntegral (-scenario.priorYears))
          (streams seed).incidentStream
    merge (x : xs) (y : ys)
      | x.begins <= y.begins = x : merge xs (y : ys)
      | otherwise = y : merge (x : xs) ys
    merge xs ys = xs <> ys

game :: Scenario -> Seed -> Calibration -> MSF Identity Action World
game scenario seed cal = feedback Nothing $ proc (action, seen) -> do
  now <- clock first -< ()
  (decided, rulers) <-
    fiscal scenario.authority scenario.volatility.politicalTurnover cal gens
      -<
        (seen, action.wishes, action.appeal)
  disturbance <-
    disturbances
      timeStep
      scenario.volatility
      scenario.shocks
      (incidentsOf scenario seed)
      gens
      -<
        now
  outcome <-
    economy scenario.regime scenario.params cal first start
      -<
        Inputs{policy = action.policy, fiscal = decided, disturbance}
  returnA -< (World{outcome, rulers}, Just (latest outcome))
  where
    first = -scenario.priorYears * stepsPerYear
    gens = streams seed
    start = cal.initialState{confidence = scenario.initialConfidence}

latest :: Outcome -> Snapshot
latest (Running x) = x
latest (Collapsed _ x) = x

clock :: Int -> MSF Identity () Double
clock = mealy (\() n -> (fromIntegral n * timeStep, n + 1))

{- | How a simulated player decides, given the time and the latest snapshot.

This sees the true state, so it is for experiments and tests only.
-}
type Strategy = Calibration -> Double -> Maybe Snapshot -> Action

-- | Keep every instrument at its neutral setting.
steady :: Strategy
steady cal _ _ =
  Action{policy = neutralPolicy, wishes = neutralFiscal cal, appeal = silent}

-- | Run a strategy for some years from the first instant, or until the economy collapses.
play
  :: Scenario -> Seed -> Strategy -> Double -> Either CalibrationError [Outcome]
play scenario seed strategy years = do
  cal <- calibrate scenario.params
  let loop = feedback Nothing $ proc ((), seen) -> do
        now <- clock (-scenario.priorYears * stepsPerYear) -< ()
        world <- game scenario seed cal -< strategy cal now seen
        returnA -< (world.outcome, Just (latest world.outcome))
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
        neutralPolicy{policyRate = rate now}
    , wishes = neutralFiscal cal
    , appeal = silent
    }
