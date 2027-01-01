{-# LANGUAGE DeriveAnyClass #-}

{- | The prices of shares and land (docs/DESIGN.md §5.17).

They are a mirror of the economy: nothing in it reacts to them.
-}
module CentralBank.Markets
  ( Trading (..)
  , Appraisal (..)
  , Conditions (..)
  , conditions
  , opening
  , appraise
  )
where

import GHC.Generics (Generic)
import System.Random.SplitMix (SMGen)

import CentralBank.Disturbance (Fluctuation (..))
import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.State (State (..))
import CentralBank.Keep (Keep)
import CentralBank.Random (Wobble, atRest, wobble)

-- | Everything is a logarithm, relative to when the records began.
data Appraisal = Appraisal
  { shareWorth, landWorth :: !Double
  , shareExcess, landExcess :: !Double
    -- ^ What speculators pay beyond the worth.
  }
  deriving (Show, Generic)
  deriving anyclass (Keep)

data Trading = Trading
  { records :: !(Maybe Conditions)
    -- ^ How things were when the records began.
  , appraisal :: !Appraisal
  , swings :: !Wobble
  }
  deriving (Show, Generic)
  deriving anyclass (Keep)

opening :: SMGen -> Trading
opening luck =
  Trading
    { records = Nothing
    , appraisal = Appraisal 0 0 0 0
    , swings = atRest luck
    }

{- | Given the latest state of the economy, how news move the share prices, for how long
a bubble has been growing, and whether one is losing its air slowly.
-}
appraise
  :: Double
  -- ^ Time step, in years.
  -> Fluctuation
  -> (Maybe Snapshot, Double, Maybe Double, Bool)
  -> Trading
  -> (Markets, Trading)
appraise dt trading (seen, mood, frenzy, waning) before =
  ( Markets
      { shares =
          Quote
            { price =
                exp
                  ( x.shareWorth
                      + x.shareExcess
                      + 0.2 * spirits
                      + mood
                      + noise
                  )
            , worth = exp x.shareWorth
            }
      , land =
          Quote
            { price = exp (x.landWorth + x.landExcess)
            , worth = exp x.landWorth
            }
      , frenzy
      }
  , Trading{records, appraisal = x, swings}
  )
  where
    (noise, swings) =
      wobble dt trading.persistence trading.deviation before.swings
    (x, spirits, records) = case seen of
      Nothing -> (before.appraisal, 0, before.records)
      Just now ->
        let start = maybe (conditions now) id before.records
         in ( revalued start now before.appraisal
            , now.state.confidence - start.confidence
            , Just start
            )
    revalued start now x0 = next
      where
        profits = (conditions now).profits - start.profits
        interest = (conditions now).interest - start.interest
        gap = outputGap now
        next =
          Appraisal
            { shareWorth =
                x0.shareWorth
                  `towards` bounded (2.5 * profits - 4 * interest)
                  $ 0.25
            , landWorth =
                x0.landWorth `towards` bounded (1.5 * gap - 9 * interest) $ 1
            , shareExcess = case frenzy of
                Just _ -> x0.shareExcess + 0.3 * dt
                Nothing ->
                  x0.shareExcess `towards` 0 $ if waning then 1 else 0.35
            , landExcess = x0.landExcess `towards` (0.8 * x0.shareExcess) $ 0.6
            }
    towards old target years = old + (target - old) * (1 - exp (-(dt / years)))
    -- Nobody believes in a paradise, or in the end of the world.
    bounded y = 0.9 * tanh (y / 0.9)

-- | What the worth of assets depends on.
data Conditions = Conditions{profits, interest, confidence :: !Double}
  deriving (Show, Generic)
  deriving anyclass (Keep)

conditions :: Snapshot -> Conditions
conditions x =
  Conditions
    { profits = x.flow.profitShare
    , interest = x.flow.longRate - x.state.expectedInflation
    , confidence = x.state.confidence
    }
