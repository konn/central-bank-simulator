{-# LANGUAGE DeriveAnyClass #-}

-- | Reproducible random signals. All randomness in a run comes from one seed.
module CentralBank.Random
  ( Seed (..)
  , Streams (..)
  , streams
  , standardNormal

    -- * Mean-reverting signals
  , Wobble (..)
  , atRest
  , wobble
  , ornsteinUhlenbeck
  )
where

import Data.Bits (complement, xor)
import Data.Functor.Identity (Identity)
import Data.MonadicStreamFunction (MSF, mealy)
import Data.Word (Word64)
import GHC.Generics (Generic)
import System.Random.SplitMix (SMGen, mkSMGen, nextDouble, splitSMGen)

import CentralBank.Keep (Keep)

newtype Seed = Seed Word64
  deriving (Show, Eq, Ord)

{- | One independent generator per consumer, so that drawing more numbers for one
purpose never changes another. This keeps counterfactual replays comparable.
-}
data Streams = Streams
  { consumptionStream :: !SMGen
  , investmentStream :: !SMGen
  , pricingStream :: !SMGen
  , budgetStream :: !SMGen
  , incidentStream :: !SMGen
  , politicsStream :: !SMGen
  , renewalStream :: !SMGen
  , priceSurveyStream :: !SMGen
  , jobSurveyStream :: !SMGen
  , outputSurveyStream :: !SMGen
  , countryStream :: !SMGen
  , currencyStream :: !SMGen
  , bubbleStream :: !SMGen
  , beliefStream :: !SMGen
  , fashionStream :: !SMGen
  , tradingStream :: !SMGen
  , moodStream :: !SMGen
  , wageStream :: !SMGen
  }

streams :: Seed -> Streams
streams (Seed seed) = Streams{..}
  where
    (sectors, incidentStream) = splitSMGen (mkSMGen seed)
    (left, right) = splitSMGen sectors
    (consumptionStream, investmentStream) = splitSMGen left
    (pricingStream, budgetStream) = splitSMGen right
    -- A second root, so that these did not change the course of older games.
    (politicsStream, renewalStream) = splitSMGen (mkSMGen (complement seed))
    -- And a third one, for the same reason.
    (surveys, outputSurveyStream) =
      splitSMGen (mkSMGen (seed `xor` 0x5555555555555555))
    (priceSurveyStream, jobSurveyStream) = splitSMGen surveys
    countryStream = mkSMGen (seed `xor` 0x3333333333333333)
    currencyStream = mkSMGen (seed `xor` 0x0f0f0f0f0f0f0f0f)
    bubbleStream = mkSMGen (seed `xor` 0x3c3c3c3c3c3c3c3c)
    beliefStream = mkSMGen (seed `xor` 0x5a5a5a5a5a5a5a5a)
    fashionStream = mkSMGen (seed `xor` 0x6666666666666666)
    tradingStream = mkSMGen (seed `xor` 0x6969696969696969)
    moodStream = mkSMGen (seed `xor` 0x9696969696969696)
    wageStream = mkSMGen (seed `xor` 0xa5a5a5a5a5a5a5a5)

-- | A draw from the standard normal distribution (Box–Muller).
standardNormal :: SMGen -> (Double, SMGen)
standardNormal g0 = (sqrt (-2 * log (1 - u)) * cos (2 * pi * v), g2)
  where
    (u, g1) = nextDouble g0
    (v, g2) = nextDouble g1

-- | Where a random signal is, and what will move it.
data Wobble = Wobble{level :: !Double, luck :: !SMGen}
  deriving (Show, Generic)
  deriving anyclass (Keep)

atRest :: SMGen -> Wobble
atRest = Wobble 0

-- | The next value of an 'ornsteinUhlenbeck' signal, with the same parameters.
wobble :: Double -> Double -> Double -> Wobble -> (Double, Wobble)
wobble dt persistence deviation now =
  (now.level, Wobble{level = decay * now.level + kick * z, luck})
  where
    decay = exp (-(dt / persistence))
    kick = deviation * sqrt (1 - decay * decay)
    (z, luck) = standardNormal now.luck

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
  -> SMGen
  -> MSF Identity () Double
ornsteinUhlenbeck dt persistence deviation =
  mealy (const (wobble dt persistence deviation)) . atRest
