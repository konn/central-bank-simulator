{-# LANGUAGE DeriveAnyClass #-}

{- | Fads, some of which become bubbles, which grow in quiet times and burst at a moment
that nobody knows (docs/DESIGN.md §5.8).

A bubble starts as a fad that looks like any other. Unlike other incidents bubbles depend
on the state of the economy, and so on the player. Every generator is used exactly once
per time step, so that the same seed and the same decisions give the same bubbles.
-}
module CentralBank.Bubble
  ( Bubble (..)
  , bubble

    -- * Its hidden state
  , Fever (..)
  , Phase (..)
  , Remains (..)
  , sober
  , swell

    -- * How likely it is
  , buddingRate
  , burstingRate
  , landingRate
  , waryYears

    -- * Fads
  , Fad (..)
  , Stir (..)
  , Turn (..)
  , Craze (..)
  , visible
  )
where

import Control.DeepSeq (NFData)
import Data.Functor.Identity (Identity)
import Data.MonadicStreamFunction (MSF, mealy)
import GHC.Generics (Generic)
import System.Random (StdGen, uniformR)

import CentralBank.Disturbance
import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params (neutralRate)
import CentralBank.Keep (Keep)
import CentralBank.Random (Streams (..))

-- | What people are excited about, by its number in the game. It has a name only for those
-- who write about it, because it makes no difference to the economy.
newtype Fad = Fad Int
  deriving (Show, Eq, Ord, Generic)
  deriving newtype (NFData, Keep)

-- | What really happens to a fad.
data Stir = Stir{fad :: !Fad, turn :: !Turn}
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

data Turn
  = -- | A fad appears that will come to nothing.
    Passing
  | -- | A fad appears that can become a bubble.
    Sprouting
  | -- | The times became too bad for a bubble.
    Withering
  | Swelling
  | -- | Another four months have passed. Counted from one.
    Heating !Int
  | Bursting
  | -- | It loses its air slowly, without a crash.
    Settling
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

-- | What the public sees of that.
data Craze
  = Trending
  | Began
  | Overheated !Int
  | Burst
  | Settled
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

-- | Nobody can tell a harmless fad from the seed of a bubble.
visible :: Turn -> Maybe Craze
visible = \case
  Passing -> Just Trending
  Sprouting -> Just Trending
  Withering -> Nothing
  Swelling -> Just Began
  Heating n -> Just (Overheated n)
  Bursting -> Just Burst
  Settling -> Just Settled

data Bubble = Bubble
  { effect :: !Disturbance
  , stirs :: ![Stir]
    -- ^ What happened at this very moment.
  , frenzy :: !(Maybe Double)
    -- ^ For how many years a bubble has been growing.
  , waning :: !Bool
    -- ^ Whether the last one is still losing its air slowly.
  }
  deriving (Show, Eq)

data Phase
  = -- | Carries until when people remember the last bubble, and the number of years that
    -- have been quiet, and what is left of a bubble that has settled.
    Sober !Double !Double !(Maybe Remains)
  | -- | Carries since when.
    Budding !Double !Fad
  | -- | Carries since when.
    Frenzied !Double !Fad
  deriving (Show, Generic)
  deriving anyclass (Keep)

-- | Since when a bubble has been losing its air, and how large it was, from 0 to 1.
data Remains = Remains{since, size :: !Double}
  deriving (Show, Generic)
  deriving anyclass (Keep)

-- | Everything that matters for the future.
data Fever = Fever
  { phase :: !Phase
  , bursts :: ![Incident]
    -- ^ The bubbles that burst lately, newest first.
  , count :: !Int
    -- ^ How many fads there were.
  , bubbleLuck, fashionLuck :: !StdGen
  }
  deriving (Show, Generic)
  deriving anyclass (Keep)

-- | Nothing is going on, and nobody remembers a bubble.
sober :: Streams StdGen -> Fever
sober gens =
  Fever
    { phase = Sober 0 0 Nothing
    , bursts = []
    , count = 0
    , bubbleLuck = gens.bubbleStream
    , fashionLuck = gens.fashionStream
    }

{- | The probability per year that a bubble sprouts, given how often it may, the time,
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

{- | The probability per year that a bubble settles without a crash, given its age. This
takes banks that must hold clearly more capital than usual, while it is young.
-}
landingRate :: Double -> Snapshot -> Double
landingRate age x =
  max 0 (min 1 ((x.inputs.policy.capitalRequirement - 0.11) / 0.04))
    * max 0 (1 - age / 2)

-- | Given the time, and the latest state of the economy.
bubble
  :: Double
  -- ^ Time step, in years.
  -> Volatility
  -> Streams StdGen
  -> MSF Identity (Double, Maybe Snapshot) Bubble
bubble dt volatility = mealy (swell dt volatility) . sober

-- | One step of a 'bubble'.
swell
  :: Double
  -> Volatility
  -> (Double, Maybe Snapshot)
  -> Fever
  -> (Bubble, Fever)
swell dt volatility (now, seen) fever
  | volatility.bubblesPerYear <= 0 && volatility.incidentsPerYear <= 0 =
      (Bubble calm [] Nothing False, fever)
  | otherwise =
      ( Bubble
          { effect = aftermath (swelling <> deflating <> reverse recent) now
          , stirs = turns <> [Stir (Fad known) Passing | passing]
          , frenzy = case next of
              Frenzied since _ -> Just (now - since)
              _ -> Nothing
          , waning = not (null deflating)
          }
      , Fever
          { phase = next
          , bursts = recent
          , count = if passing then known + 1 else known
          , bubbleLuck
          , fashionLuck
          }
      )
  where
    Fever{phase, bursts, count} = fever
    (u, bubbleLuck) = uniformR (0, 1) fever.bubbleLuck
    (v, fashionLuck) = uniformR (0, 1) fever.fashionLuck
    within luck rate = luck < 1 - exp (-(rate * dt))
    happens = within u
    passing =
      volatility.incidentsPerYear > 0 && within v passingFadsPerYear
    settled = maybe False quiet seen
    known = case (phase, next) of
      (Sober{}, Budding _ _) -> count + 1
      _ -> count
    (next, turns, recent) = case phase of
      Sober wary quietYears remains
        | now >= wary && happens (buddingRate volatility now quietYears) ->
            ( Budding now (Fad count)
            , [Stir (Fad count) Sprouting]
            , bursts
            )
        | otherwise ->
            ( Sober wary (if settled then quietYears + dt else 0) remains
            , []
            , bursts
            )
      Budding since fad
        | maybe False rough seen ->
            (Sober now 0 Nothing, [Stir fad Withering], bursts)
        | now - since > 0.2 && happens 3 ->
            (Frenzied now fad, [Stir fad Swelling], bursts)
        | otherwise -> (phase, [], bursts)
      Frenzied since fad
        | maybe False (happens . burstingRate (now - since)) seen ->
            ( Sober (now + waryYears) 0 Nothing
            , [Stir fad Bursting]
            , Incident
                { kind = BubbleBurst
                , begins = now
                , severity = strength volatility since (now - since)
                }
                : take 3 bursts
            )
        -- One number decides about both ends, so that a bubble that nobody
        -- restrains takes the same course as if it could not settle.
        | maybe False (happens . ending (now - since)) seen ->
            ( Sober
                (now + waryYears)
                0
                (Just (Remains now (min 1 (now - since))))
            , [Stir fad Settling]
            , bursts
            )
        | otherwise ->
            ( phase
            , [ Stir fad (Heating (thirds now))
              | thirds now > thirds (now - dt)
              ]
            , bursts
            )
        where
          thirds t = floor (3 * (t - since) + 1e-6) :: Int
          ending age x = burstingRate age x + landingRate age x
    -- It does not fade while it lasts, so it always begins just now.
    swelling =
      [ Incident{kind = Mania, begins = now, severity = min 1 (now - since)}
      | Frenzied since _ <- [next]
      ]
    deflating =
      [ Incident{kind = Mania, begins = now, severity = size * left}
      | Sober _ _ (Just (Remains since size)) <- [next]
      , let left = 1 - (now - since) / waningYears
      , left > 0
      ]
    quiet x =
      x.flow.creditSupply > 0.99
        && unemployment x < 0.08
        && abs (x.flow.inflation - 0.02) < 0.03
    -- What has begun to grow does not mind a little trouble.
    rough x =
      x.flow.creditSupply < 0.9
        || unemployment x > 0.1
        || abs (x.flow.inflation - 0.02) > 0.06

-- | For how many years after a bubble has burst no other one can sprout.
waryYears :: Double
waryYears = 4

-- | How long it takes until nothing is left of a bubble that has settled.
waningYears :: Double
waningYears = 1.5

-- | How often something becomes popular without any consequences.
passingFadsPerYear :: Double
passingFadsPerYear = 0.7

-- | The longer a bubble has grown, the harder the fall.
strength :: Volatility -> Double -> Double -> Double
strength volatility since age =
  min 1.5 (0.5 + 0.25 * age) * (1 + 0.3 * escalationAt volatility since)
