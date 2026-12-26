{-# LANGUAGE DeriveAnyClass #-}

{- | Bubbles, which grow in quiet times and burst at a moment that nobody knows
(docs/DESIGN.md §5.8).

Unlike other incidents they depend on the state of the economy, and so on the player.
Exactly one random number is drawn per time step, so that the same seed and the same
decisions give the same bubbles.
-}
module CentralBank.Bubble
  ( Bubble (..)
  , bubble
  , buddingRate
  , burstingRate
  )
where

import Data.Functor.Identity (Identity)
import Data.MonadicStreamFunction (MSF, mealy)
import System.Random.SplitMix (SMGen, nextDouble)

import CentralBank.Disturbance
import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params (neutralRate)

data Bubble = Bubble
  { effect :: !Disturbance
  , struck :: !(Maybe IncidentKind)
    -- ^ Whether a bubble began or burst at this very moment.
  }
  deriving (Show, Eq)

data Phase
  = -- | Carries the number of years that have been quiet.
    Sober !Double
  | -- | Carries when it began.
    Frenzied !Double

{- | The probability per year that a bubble begins, given how often it may, the time,
and for how many years nothing has been wrong. Never under a predecessor.
-}
buddingRate :: Volatility -> Double -> Double -> Double
buddingRate volatility now quietYears
  | now <= 0 = 0
  | otherwise =
      volatility.bubblesPerYear
        * (1 + escalationAt volatility now)
        * min 1 (quietYears / 2)

{- | The probability per year that a bubble bursts, given its age. Dear money and
trouble in the banks bring the end forward.
-}
burstingRate :: Double -> Snapshot -> Double
burstingRate age x =
  0.05
    + 0.2 * age
    + 15 * max 0 (x.inputs.policy.policyRate - neutralRate)
    + 3 * (1 - x.flow.creditSupply)

-- | Given the time, and the latest state of the economy.
bubble
  :: Double
  -- ^ Time step, in years.
  -> Volatility
  -> SMGen
  -> MSF Identity (Double, Maybe Snapshot) Bubble
bubble dt volatility luck
  | volatility.bubblesPerYear <= 0 = pure (Bubble calm Nothing)
  | otherwise = mealy step (Sober 0, [], luck)
  where
    step (now, seen) (phase, bursts, g) =
      ( Bubble{effect = aftermath (swelling <> reverse recent) now, struck}
      , (next, recent, g')
      )
      where
        (u, g') = nextDouble g
        happens rate = u < 1 - exp (-(rate * dt))
        (next, struck, recent) = case phase of
          Sober quietYears
            | happens (buddingRate volatility now quietYears) ->
                (Frenzied now, Just Mania, bursts)
            | otherwise ->
                ( Sober (if maybe False quiet seen then quietYears + dt else 0)
                , Nothing
                , bursts
                )
          Frenzied since
            | maybe False (happens . burstingRate (now - since)) seen ->
                ( Sober 0
                , Just BubbleBurst
                , Incident
                    { kind = BubbleBurst
                    , begins = now
                    , severity = strength volatility since (now - since)
                    }
                    : take 3 bursts
                )
            | otherwise -> (phase, Nothing, bursts)
        -- It does not fade while it lasts, so it always begins just now.
        swelling =
          [ Incident{kind = Mania, begins = now, severity = min 1 (now - since)}
          | Frenzied since <- [next]
          ]
    quiet x =
      x.flow.creditSupply > 0.99
        && unemployment x < 0.08
        && abs (x.flow.inflation - 0.02) < 0.03

-- | The longer a bubble has grown, the harder the fall.
strength :: Volatility -> Double -> Double -> Double
strength volatility since age =
  min 1.5 (0.5 + 0.25 * age) * (1 + 0.3 * escalationAt volatility since)
