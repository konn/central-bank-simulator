{-# LANGUAGE DeriveAnyClass #-}

{- | Waves of wage demands, which grow or die down with what the player does
(docs/DESIGN.md §5.21).

Most signs of a wave come to nothing. Like bubbles, waves depend on the state of the
economy. The generator is used exactly once per time step, so that the same seed and the
same decisions give the same waves.
-}
module CentralBank.Wages
  ( Wave (..)
  , Stage (..)
  , wave
  , pressure
  , wagePushOf
  , momentumOf
  )
where

import Control.DeepSeq (NFData)
import Data.Functor.Identity (Identity)
import Data.MonadicStreamFunction (MSF, mealy)
import GHC.Generics (Generic)
import System.Random.SplitMix (SMGen, nextDouble)

import CentralBank.Disturbance
import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params (inflationTarget, normalEmployment)
import CentralBank.Economy.State (State (..))

-- | What the newspapers can write about a wave. Nobody notices one that dies down before
-- it has spread.
data Stage
  = -- | Somebody demands more. Whether others follow, nobody can tell yet.
    Stirring
  | Spreading
  | Raging
  | Settling
  deriving (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving anyclass (NFData)

data Wave = Wave
  { effect :: !Disturbance
  , stages :: ![Stage]
    -- ^ What happened at this very moment.
  }
  deriving (Show, Eq)

data Phase
  = -- | Carries until when nobody wants to strike again.
    Restful !Double
  | -- | Carries since when, the momentum, and the latest stage that was noticed.
    Rallying !Double !Double !Stage

{- | How strongly the state of the economy drives a wave. Rising prices and scarce workers
do, but trust in stable prices and unemployment hold it back. Public work (§5.6) does not
make workers scarce, so those who do it count as unemployed here.
-}
pressure :: Snapshot -> Double
pressure x =
  share ((x.flow.inflation - inflationTarget) / 0.03)
    + share ((normal - jobless) / 0.02)
    - 0.8 * x.state.priceTrust
    - share ((jobless - normal) / 0.03)
  where
    normal = 1 - normalEmployment
    jobless = 1 - x.flow.employmentRate
    share = max 0 . min 1

-- | By how much a wave with the given momentum, from 0 to 1, speeds up wages.
wagePushOf :: Double -> Double
wagePushOf momentum = 0.03 * momentum

momentumOf :: Disturbance -> Double
momentumOf x = x.wagePush / wagePushOf 1

{- | Given the time, the latest state of the economy, and whether a bubble is growing. No
wave begins during a bubble, under a predecessor, or while prices are already racing.
-}
wave
  :: Double
  -- ^ Time step, in years.
  -> Volatility
  -> SMGen
  -> MSF Identity (Double, Maybe Snapshot, Bool) Wave
wave dt volatility gen
  | volatility.wavesPerYear <= 0 = pure (Wave calm [])
  | otherwise = mealy step (Restful 0, gen)
  where
    step (now, seen, bubbling) (phase, g) =
      ( Wave
          { effect = calm{wagePush = wagePushOf (momentum next)}
          , stages
          }
      , (next, g')
      )
      where
        (luck, g') = nextDouble g
        (next, stages) = case (phase, seen) of
          (Restful wary, Just x)
            | now > 0
            , now >= wary
            , not bubbling
            , x.flow.inflation < 0.06
            , luck < 1 - exp (-(volatility.wavesPerYear * dt)) ->
                (Rallying now 0.05 Stirring, [Stirring])
          (Rallying since m heard, Just x)
            | m < 0.02 -> (Restful (now + restingYears), [])
            | otherwise ->
                let m' = max 0 (min 1 (m + dt * growth (now - since) m x))
                    (heard', told) = notice heard m'
                 in (Rallying since m' heard', told)
          _ -> (phase, [])
    momentum = \case
      Restful _ -> 0
      Rallying _ m _ -> m
    -- People tire of it after a year.
    growth age m x =
      2 * m * (1 - m) * pressure x - (0.15 + 0.5 * max 0 (age - 1)) * m
    -- It may spread again after it has settled.
    notice heard m
      | heard == Stirring && m > 0.2 = (Spreading, [Spreading])
      | heard == Spreading && m > 0.6 = (Raging, [Raging])
      | heard > Stirring && m < 0.1 = (Stirring, [Settling])
      | otherwise = (heard, [])

-- | For how many years after a wave no other one begins.
restingYears :: Double
restingYears = 2
