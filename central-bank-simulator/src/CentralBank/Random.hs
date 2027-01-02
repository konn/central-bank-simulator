{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingVia #-}

-- | Reproducible random signals. All randomness in a run comes from one seed.
module CentralBank.Random
  ( Seed (..)
  , Streams (..)
  , streams

    -- * Mean-reverting signals
  , Wobble (..)
  , atRest
  , wobble
  , ornsteinUhlenbeck
  )
where

import Data.Functor.Identity (Identity)
import Data.MonadicStreamFunction (MSF, mealy)
import Data.Traversable (mapAccumL)
import Data.Tuple (swap)
import Data.Word (Word64)
import GHC.Generics (Generic, Generic1, Generically1 (..))
import System.Random (StdGen, mkStdGen64, splitGen)
import System.Random.MWC.Distributions (standard)
import System.Random.Stateful (runStateGen)

import CentralBank.Keep (Keep)

newtype Seed = Seed Word64
  deriving (Show, Eq, Ord)

{- | One independent generator per consumer, so that drawing more numbers for one
purpose never changes another. This keeps counterfactual replays comparable.

Add new ones at the end. That leaves the others as they are, so that older games still
lead to the same statistics.
-}
data Streams g = Streams
  { consumptionStream :: !g
  , investmentStream :: !g
  , pricingStream :: !g
  , budgetStream :: !g
  , incidentStream :: !g
  , politicsStream :: !g
  , renewalStream :: !g
  , priceSurveyStream :: !g
  , jobSurveyStream :: !g
  , outputSurveyStream :: !g
  , countryStream :: !g
  , currencyStream :: !g
  , bubbleStream :: !g
  , beliefStream :: !g
  , fashionStream :: !g
  , tradingStream :: !g
  , moodStream :: !g
  , wageStream :: !g
  }
  deriving stock (Functor, Foldable, Traversable, Generic1)
  deriving (Applicative) via Generically1 Streams

streams :: Seed -> Streams StdGen
streams (Seed seed) =
  snd (mapAccumL (\g () -> swap (splitGen g)) (mkStdGen64 seed) (pure ()))

-- | Where a random signal is, and what will move it.
data Wobble = Wobble{level :: !Double, luck :: !StdGen}
  deriving stock (Show, Generic)
  deriving anyclass (Keep)

atRest :: StdGen -> Wobble
atRest = Wobble 0

-- | The next value of an 'ornsteinUhlenbeck' signal, with the same parameters.
wobble :: Double -> Double -> Double -> Wobble -> (Double, Wobble)
wobble dt persistence deviation now =
  (now.level, Wobble{level = decay * now.level + kick * z, luck})
  where
    decay = exp (-(dt / persistence))
    kick = deviation * sqrt (1 - decay * decay)
    (z, luck) = runStateGen now.luck standard

{- | A mean-reverting random signal, sampled exactly. It starts at zero and tends
to the given standard deviation.
-}
ornsteinUhlenbeck
  :: Double
  -- ^ Sampling interval.
  -> Double
  -- ^ Persistence, in the same unit as the interval.
  -> Double
  -- ^ Long-run standard deviation.
  -> StdGen
  -> MSF Identity () Double
ornsteinUhlenbeck dt persistence deviation =
  mealy (const (wobble dt persistence deviation)) . atRest
