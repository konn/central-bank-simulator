{-# LANGUAGE Arrows #-}
{-# LANGUAGE DeriveAnyClass #-}

-- | What happens to the economy without anyone deciding it (docs/DESIGN.md §5.8).
module CentralBank.Disturbance
  ( Fluctuation (..)
  , Volatility (..)
  , ordinary
  , still
  , SupplyShock (..)
  , disturbances
  )
where

import Control.Arrow (returnA)
import Control.DeepSeq (NFData)
import Data.Functor.Identity (Identity)
import Data.MonadicStreamFunction (MSF)
import GHC.Generics (Generic)

import CentralBank.Economy.Dynamics (Disturbance (..))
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
    }

-- | No fluctuations at all, for experiments.
still :: Volatility
still = Volatility none none none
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

-- | Fluctuations and scheduled shocks, given the current time.
disturbances
  :: Double
  -- ^ Time step, in years.
  -> Volatility
  -> [SupplyShock]
  -> Streams
  -> MSF Identity Double Disturbance
disturbances dt volatility shocks gens = proc now -> do
  consumptionNoise <- signal volatility.consumption gens.consumptionStream -< ()
  investmentNoise <- signal volatility.investment gens.investmentStream -< ()
  pricingNoise <- signal volatility.pricing gens.pricingStream -< ()
  let active = [x | x <- shocks, x.begins <= now, now < x.ends]
  returnA
    -<
      Disturbance
        { capacityLoss = min 0.9 (sum [x.capacityLoss | x <- active])
        , costPush = sum [x.costPush | x <- active]
        , consumptionNoise
        , investmentNoise
        , pricingNoise
        }
  where
    signal x = ornsteinUhlenbeck dt x.persistence x.deviation
