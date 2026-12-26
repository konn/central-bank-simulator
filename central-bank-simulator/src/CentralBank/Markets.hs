{-# LANGUAGE Arrows #-}

{- | The prices of shares and land (docs/DESIGN.md §5.17).

They are a mirror of the economy: nothing in it reacts to them.
-}
module CentralBank.Markets
  ( appraise
  )
where

import Control.Arrow (returnA)
import Data.Functor.Identity (Identity)
import Data.MonadicStreamFunction (MSF, mealy)
import System.Random.SplitMix (SMGen)

import CentralBank.Disturbance (Fluctuation (..))
import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.State (State (..))
import CentralBank.Random (ornsteinUhlenbeck)

-- | Everything is a logarithm, relative to when the records began.
data Appraisal = Appraisal
  { shareWorth, landWorth :: !Double
  , shareExcess, landExcess :: !Double
    -- ^ What speculators pay beyond the worth.
  }

{- | Given the latest state of the economy, how news move the share prices, for how long
a bubble has been growing, and whether one is losing its air slowly.
-}
appraise
  :: Double
  -- ^ Time step, in years.
  -> Fluctuation
  -> SMGen
  -> MSF Identity (Maybe Snapshot, Double, Maybe Double, Bool) Markets
appraise dt trading luck = proc (seen, mood, frenzy, waning) -> do
  noise <- ornsteinUhlenbeck dt trading.persistence trading.deviation luck -< ()
  (x, spirits) <-
    mealy step (Nothing, Appraisal 0 0 0 0) -< (seen, frenzy, waning)
  returnA
    -<
      Markets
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
  where
    step (Nothing, _, _) old = ((snd old, 0), old)
    step (Just now, frenzy, waning) (first, x) =
      ((next, spirits), (Just start, next))
      where
        start = maybe (conditions now) id first
        spirits = now.state.confidence - start.confidence
        profits = (conditions now).profits - start.profits
        interest = (conditions now).interest - start.interest
        gap = outputGap now
        next =
          Appraisal
            { shareWorth =
                x.shareWorth
                  `towards` bounded (2.5 * profits - 4 * interest)
                  $ 0.25
            , landWorth =
                x.landWorth `towards` bounded (1.5 * gap - 9 * interest) $ 1
            , shareExcess = case frenzy of
                Just _ -> x.shareExcess + 0.3 * dt
                Nothing ->
                  x.shareExcess `towards` 0 $ if waning then 1 else 0.35
            , landExcess = x.landExcess `towards` (0.8 * x.shareExcess) $ 0.6
            }
    towards old target years = old + (target - old) * (1 - exp (-(dt / years)))
    -- Nobody believes in a paradise, or in the end of the world.
    bounded y = 0.9 * tanh (y / 0.9)

-- | What the worth of assets depends on.
data Conditions = Conditions{profits, interest, confidence :: !Double}

conditions :: Snapshot -> Conditions
conditions x =
  Conditions
    { profits = x.flow.profitShare
    , interest = x.flow.longRate - x.state.expectedInflation
    , confidence = x.state.confidence
    }
