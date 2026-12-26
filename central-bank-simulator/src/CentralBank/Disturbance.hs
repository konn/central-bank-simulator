{-# LANGUAGE Arrows #-}
{-# LANGUAGE DeriveAnyClass #-}

-- | What happens to the economy without anyone deciding it (docs/DESIGN.md §5.8).
module CentralBank.Disturbance
  ( Fluctuation (..)
  , Volatility (..)
  , ordinary
  , still
  , SupplyShock (..)
  , shortageAt

    -- * Incidents
  , Incident (..)
  , IncidentKind (..)
  , Impact (..)
  , impactOf
  , fromAbroad
  , randomIncidents
  , disturbances
  )
where

import Control.Arrow (returnA)
import Control.DeepSeq (NFData)
import Data.Functor.Identity (Identity)
import Data.List (unfoldr)
import Data.MonadicStreamFunction (MSF)
import GHC.Generics (Generic)
import System.Random.SplitMix (SMGen, nextDouble)

import CentralBank.Economy.Dynamics (Disturbance (..), calm)
import CentralBank.Economy.Dynamics qualified as Dynamics
import CentralBank.Random

-- | A small, persistent deviation of a sector from its behavioural equation.
data Fluctuation = Fluctuation
  { deviation :: !Double
  , persistence :: !Double
    -- ^ In years.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

data Volatility = Volatility
  { consumption :: !Fluctuation
  , investment :: !Fluctuation
  , pricing :: !Fluctuation
  , currency :: !Fluctuation
    -- ^ How much weaker investors want the currency to be. Only for open economies.
  , incidentsPerYear :: !Double
    -- ^ How often something newsworthy happens, on average.
  , politicalTurnover :: !Double
    -- ^ Scales the probability that the government changes. Zero means never.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

-- | The fluctuations used in play.
ordinary :: Volatility
ordinary =
  Volatility
    { consumption = Fluctuation 0.01 0.5
    , investment = Fluctuation 0.003 0.75
    , pricing = Fluctuation 0.005 0.25
    , currency = Fluctuation 0.04 0.5
    , incidentsPerYear = 2
    , politicalTurnover = 1
    }

-- | No fluctuations, no random incidents and no changes of government, for experiments.
still :: Volatility
still = Volatility none none none none 0 0
  where
    none = Fluctuation 0 1

-- | A temporary shortage of resources.
data SupplyShock = SupplyShock
  { begins :: !Double
  , ends :: !Double
  , capacityLoss :: !Double
  , costPush :: !Double
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

-- | Whether a scheduled shortage is in effect at the given time.
shortageAt :: [SupplyShock] -> Double -> Bool
shortageAt shocks now = any (inEffect now) shocks

inEffect :: Double -> SupplyShock -> Bool
inEffect now x = x.begins <= now && now < x.ends

{- | Something that happens to the economy at a known moment. Its effect is strongest
at once and then fades away.
-}
data Incident = Incident
  { kind :: !IncidentKind
  , begins :: !Double
  , severity :: !Double
    -- ^ One is typical.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

data IncidentKind
  = CostlyResources
  | CheapResources
  | PoorHarvest
  | RichHarvest
  | MarketRally
  | MarketCrash
  | Invention
  | Scandal
  | Festivity
  | Epidemic
  | Disaster
  | BankRumour
  | CapitalFlight
  | CapitalInflow
  | ForeignRecession
  | ForeignBoom
  | ForeignTightening
  deriving (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving anyclass (NFData)

data Impact = Impact
  { peak :: !Disturbance
  , fading :: !Double
    -- ^ Years until about a third of the effect is left.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

-- | The effect of an incident of typical severity.
impactOf :: IncidentKind -> Impact
impactOf = \case
  CostlyResources -> Impact calm{Dynamics.costPush = 0.02} 0.75
  CheapResources -> Impact calm{Dynamics.costPush = -0.015} 0.75
  PoorHarvest -> Impact calm{pricingNoise = 0.012} 0.5
  RichHarvest -> Impact calm{pricingNoise = -0.01} 0.5
  MarketRally ->
    Impact calm{consumptionNoise = 0.012, investmentNoise = 0.004} 1
  MarketCrash ->
    Impact calm{consumptionNoise = -0.02, investmentNoise = -0.006} 1
  Invention -> Impact calm{investmentNoise = 0.006} 1.5
  Scandal -> Impact calm{investmentNoise = -0.006} 1
  Festivity -> Impact calm{consumptionNoise = 0.02} 0.5
  Epidemic -> Impact calm{consumptionNoise = -0.03} 0.5
  Disaster ->
    Impact
      calm{capacityLoss = 0.08, costPush = 0.01, investmentNoise = 0.003}
      0.75
  BankRumour -> Impact calm{flight = 0.35} 0.5
  CapitalFlight -> Impact calm{outflow = 0.12} 1
  CapitalInflow -> Impact calm{outflow = -0.08} 1
  ForeignRecession -> Impact calm{worldDemand = -0.12} 1
  ForeignBoom -> Impact calm{worldDemand = 0.1} 1
  ForeignTightening -> Impact calm{foreignRate = 0.02} 1.5

-- | Whether it can only happen to a country that trades with others.
fromAbroad :: IncidentKind -> Bool
fromAbroad = (>= CapitalFlight)

{- | An endless series of incidents after the given time, in chronological order.
Empty if they never happen.
-}
randomIncidents
  :: Bool
  -- ^ Whether the country trades with others.
  -> Double
  -> Double
  -> SMGen
  -> [Incident]
randomIncidents trades perYear start
  | perYear <= 0 = const []
  | otherwise = unfoldr (Just . next) . (,) start
  where
    next (before, g0) = (Incident{..}, (begins, g3))
      where
        (wait, g1) = nextDouble g0
        (pick, g2) = nextDouble g1
        (strength, g3) = nextDouble g2
        -- Never two at almost the same time.
        begins = before + (0.25 - 0.75 * log (1 - wait)) / perYear
        kind = toEnum (min (kinds - 1) (floor (pick * fromIntegral kinds)))
        severity = 0.6 + 0.8 * strength
    -- Those from abroad are the last ones.
    kinds =
      length [x | x <- [minBound .. maxBound], trades || not (fromAbroad x)]

-- | The sum of all fading effects at the given time.
aftermath :: [Incident] -> Double -> Disturbance
aftermath incidents now =
  foldl' add calm (takeWhile ((<= now) . (.begins)) incidents)
  where
    add total x =
      Disturbance
        { capacityLoss = sumOf (.capacityLoss)
        , costPush = sumOf (.costPush)
        , consumptionNoise = sumOf (.consumptionNoise)
        , investmentNoise = sumOf (.investmentNoise)
        , pricingNoise = sumOf (.pricingNoise)
        , flight = sumOf (.flight)
        , outflow = sumOf (.outflow)
        , worldDemand = sumOf (.worldDemand)
        , foreignRate = sumOf (.foreignRate)
        }
      where
        impact = impactOf x.kind
        weight = x.severity * exp ((x.begins - now) / impact.fading)
        sumOf :: (Disturbance -> Double) -> Double
        sumOf f = f total + weight * f impact.peak

-- | Fluctuations, scheduled shocks and incidents, given the current time.
disturbances
  :: Double
  -- ^ Time step, in years.
  -> Volatility
  -> [SupplyShock]
  -> [Incident]
  -- ^ In chronological order. May be endless.
  -> Streams
  -> MSF Identity Double Disturbance
disturbances dt volatility shocks incidents gens = proc now -> do
  consumptionNoise <- signal volatility.consumption gens.consumptionStream -< ()
  investmentNoise <- signal volatility.investment gens.investmentStream -< ()
  pricingNoise <- signal volatility.pricing gens.pricingStream -< ()
  outflow <- signal volatility.currency gens.currencyStream -< ()
  let active = filter (inEffect now) shocks
      after = aftermath incidents now
  returnA
    -<
      Disturbance
        { capacityLoss =
            min 0.9 (after.capacityLoss + sum [x.capacityLoss | x <- active])
        , costPush = after.costPush + sum [x.costPush | x <- active]
        , consumptionNoise = consumptionNoise + after.consumptionNoise
        , investmentNoise = investmentNoise + after.investmentNoise
        , pricingNoise = pricingNoise + after.pricingNoise
        , flight = after.flight
        , outflow = outflow + after.outflow
        , worldDemand = after.worldDemand
        , foreignRate = after.foreignRate
        }
  where
    signal x = ornsteinUhlenbeck dt x.persistence x.deviation
