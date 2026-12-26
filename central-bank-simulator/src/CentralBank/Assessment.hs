{-# LANGUAGE DeriveAnyClass #-}

{- | How well a period in office went (docs/DESIGN.md §8.7).

The four fields are never added up: which of them matters most is a political
question, and the trust in the governor does not even include fairness.
-}
module CentralBank.Assessment
  ( Field (..)
  , Grade (..)
  , Mark (..)
  , assess
  )
where

import Control.DeepSeq (NFData)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import GHC.Generics (Generic)

import CentralBank.Economy (stepsPerYear)
import CentralBank.Report (Alarm (..), Report (..))

data Field = Prices | Jobs | Finance | Fairness
  deriving (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving anyclass (NFData)

data Grade = Poor | Passable | Good | Excellent
  deriving (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving anyclass (NFData)

data Mark = Mark
  { field :: !Field
  , grade :: !Grade
  , evidence :: !Double
    -- ^ What the grade is based on; see 'assess'.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

{- | One mark per field, for a period given by its reports, newest first.

The evidence is, in this order: the mean distance of inflation from its target; the
mean unemployment beyond the usual 5%; the share of time during which banks could not
lend freely, or investors turned away from public debt; and by how much the workers' share of income and wealth rose.
-}
assess :: NonEmpty Report -> [Mark]
assess period =
  [ Mark Prices (belowEach (0.01, 0.02, 0.04) distance) distance
  , Mark Jobs (belowEach (0.0075, 0.02, 0.04) joblessness) joblessness
  , Mark Finance (belowEach (0.001, 0.05, 0.15) tightness) tightness
  , Mark Fairness (belowEach (-0.005, 0.005, 0.02) (-gain)) gain
  ]
  where
    distance = mean (\x -> abs (x.inflation - 0.02)) period
    joblessness = mean (\x -> max 0 (x.unemployment - 0.05)) period
    tightness = mean (\x -> if strained x then 1 else 0) period
    strained x = x.creditSupply < 0.99 || x.debtAlarm > Quiet
    gain =
      mean share (yearFrom period)
        - mean share (yearFrom (NonEmpty.reverse period))
    share x = (x.workerIncomeShare + x.workerWealthShare) / 2
    yearFrom xs =
      NonEmpty.head xs NonEmpty.:| take (stepsPerYear - 1) (NonEmpty.tail xs)

belowEach :: (Double, Double, Double) -> Double -> Grade
belowEach (excellent, good, passable) x
  | x < excellent = Excellent
  | x < good = Good
  | x < passable = Passable
  | otherwise = Poor

mean :: (a -> Double) -> NonEmpty a -> Double
mean f xs = sum (fmap f xs) / fromIntegral (length xs)
