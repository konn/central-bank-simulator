{-# LANGUAGE Arrows #-}
{-# LANGUAGE DeriveAnyClass #-}

-- | What happens to the economy without anyone deciding it (docs/DESIGN.md §5.8).
module CentralBank.Disturbance
  ( Fluctuation (..)
  , Volatility (..)
  , ordinary
  , uneventful
  , still
  , escalationAt
  , SupplyShock (..)
  , shortageAt

    -- * Incidents
  , Incident (..)
  , IncidentKind (..)
  , Impact (..)
  , impactOf
  , fromAbroad
  , randomIncidents
  , aftermath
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
  , shareTrading :: !Fluctuation
    -- ^ Of share prices. It has no effect on the economy.
  , incidentsPerYear :: !Double
    -- ^ How often something newsworthy happens, on average.
  , escalation :: !Double
    -- ^ How much more, and how much stronger, incidents become over the first ten
    -- years. Zero means not at all.
  , bubblesPerYear :: !Double
    -- ^ How often a bubble begins in quiet times, see "CentralBank.Bubble".
  , wavesPerYear :: !Double
    -- ^ How often workers begin to demand more, see "CentralBank.Wages".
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
    , shareTrading = Fluctuation 0.05 0.3
    , incidentsPerYear = 2
    , escalation = 1
    , bubblesPerYear = 0.3
    , wavesPerYear = 0.4
    , politicalTurnover = 1
    }

-- | Without bubbles and waves of wage demands, and with incidents that never become worse.
uneventful :: Volatility -> Volatility
uneventful v = v{escalation = 0, bubblesPerYear = 0, wavesPerYear = 0}

-- | How far the escalation has gone at the given time, from 0 to 'escalation'.
escalationAt :: Volatility -> Double -> Double
escalationAt v now = v.escalation * max 0 (min 1 (now / 10))

-- | No fluctuations, no random incidents and no changes of government, for experiments.
still :: Volatility
still = Volatility none none none none none 0 0 0 0 0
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
  | -- | A bubble begins. This and the next one never happen at random.
    Mania
  | BubbleBurst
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
  CostlyResources ->
    Impact calm{Dynamics.costPush = 0.02, marketMood = -0.05} 0.75
  CheapResources -> Impact calm{Dynamics.costPush = -0.015} 0.75
  PoorHarvest -> Impact calm{pricingNoise = 0.012} 0.5
  RichHarvest -> Impact calm{pricingNoise = -0.01} 0.5
  MarketRally ->
    Impact
      calm{consumptionNoise = 0.012, investmentNoise = 0.004, marketMood = 0.2}
      1
  MarketCrash ->
    Impact
      calm
        { consumptionNoise = -0.02
        , investmentNoise = -0.006
        , marketMood = -0.4
        }
      1
  Invention -> Impact calm{investmentNoise = 0.006, marketMood = 0.12} 1.5
  Scandal -> Impact calm{investmentNoise = -0.006, marketMood = -0.12} 1
  Festivity -> Impact calm{consumptionNoise = 0.02} 0.5
  Epidemic -> Impact calm{consumptionNoise = -0.03, marketMood = -0.2} 0.5
  Disaster ->
    Impact
      calm
        { capacityLoss = 0.08
        , costPush = 0.01
        , investmentNoise = 0.003
        , marketMood = -0.1
        }
      0.75
  BankRumour -> Impact calm{flight = 0.35, marketMood = -0.1} 0.5
  Mania -> Impact calm{exuberance = 1, consumptionNoise = 0.01} 3
  BubbleBurst ->
    Impact calm{exuberance = -2, consumptionNoise = -0.04} 1.25
  CapitalFlight -> Impact calm{outflow = 0.12, marketMood = -0.15} 1
  CapitalInflow -> Impact calm{outflow = -0.08, marketMood = 0.1} 1
  ForeignRecession -> Impact calm{worldDemand = -0.12, marketMood = -0.1} 1
  ForeignBoom -> Impact calm{worldDemand = 0.1, marketMood = 0.08} 1
  ForeignTightening -> Impact calm{foreignRate = 0.02} 1.5

-- | Whether it can only happen to a country that trades with others.
fromAbroad :: IncidentKind -> Bool
fromAbroad = (>= CapitalFlight)

-- | What makes a game turn. More likely as time goes by.
dramatic :: IncidentKind -> Bool
dramatic =
  ( `elem`
      [ MarketRally
      , MarketCrash
      , Invention
      , Epidemic
      , Disaster
      , CapitalFlight
      , CapitalInflow
      , ForeignRecession
      , ForeignBoom
      ]
  )

{- | An endless series of incidents after the given time, in chronological order.
Empty if they never happen.

With a full escalation, after ten years they are half again as frequent and three tenths
stronger, and the dramatic ones are twice as likely as the others.
-}
randomIncidents
  :: Bool
  -- ^ Whether the country trades with others.
  -> Volatility
  -> Double
  -> SMGen
  -> [Incident]
randomIncidents trades volatility start
  | volatility.incidentsPerYear <= 0 = const []
  | otherwise = unfoldr (Just . next) . (,) start
  where
    next (before, g0) = (Incident{..}, (begins, g3))
      where
        (wait, g1) = nextDouble g0
        (pick, g2) = nextDouble g1
        (strength, g3) = nextDouble g2
        -- Never two at almost the same time.
        begins =
          before
            + (0.25 - 0.75 * log (1 - wait))
              / ( volatility.incidentsPerYear
                    * (1 + 0.5 * escalationAt volatility before)
                )
        heat = escalationAt volatility begins
        kind =
          choose [(x, if dramatic x then 1 + heat else 1) | x <- kinds] pick
        severity = (0.6 + 0.8 * strength) * (1 + 0.3 * heat)
    kinds =
      [ x
      | x <- [minBound .. maxBound]
      , trades || not (fromAbroad x)
      , x `notElem` [Mania, BubbleBurst]
      ]

-- | Pick by relative weights, given a number in [0, 1).
choose :: [(IncidentKind, Double)] -> Double -> IncidentKind
choose weighted pick = go weighted (pick * sum (map snd weighted))
  where
    go ((x, w) : rest@(_ : _)) left
      | left < w = x
      | otherwise = go rest (left - w)
    go [(x, _)] _ = x
    go [] _ = Festivity

-- | The sum of all fading effects at the given time, of incidents in chronological order.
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
        , exuberance = sumOf (.exuberance)
        , marketMood = sumOf (.marketMood)
        , wagePush = sumOf (.wagePush)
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
        , exuberance = after.exuberance
        , marketMood = after.marketMood
        , wagePush = after.wagePush
        }
  where
    signal x = ornsteinUhlenbeck dt x.persistence x.deviation
