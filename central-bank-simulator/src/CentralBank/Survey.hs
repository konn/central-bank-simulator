{-# LANGUAGE DeriveAnyClass #-}

{- | How the statistics office measures the economy (docs/DESIGN.md §8.1).

Prices, jobs and output are published late and with errors, which later revisions
make smaller. Land prices are only late. Interest rates, share prices, bank supervision
and opinion polls are exact.
-}
module CentralBank.Survey
  ( Precision (..)
  , Errors (..)
  , Bureau (..)
  , staffed
  , measure
  , measurement
  , Observation (..)
  , observe
  , known

    -- * Calendar
  , monthly
  , quarterly
  )
where

import Control.DeepSeq (NFData)
import Data.Functor.Identity (Identity)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.MonadicStreamFunction (MSF, mealy)
import GHC.Generics (Generic)
import System.Random (StdGen)

import CentralBank.Economy (Snapshot, stepsPerYear, timeStep)
import CentralBank.Keep (Keep)
import CentralBank.Random (Streams (..), Wobble, atRest, wobble)
import CentralBank.Report (Report (..), publish)

data Precision
  = -- | Everything is known at once.
    Exact
  | -- | Late, with errors, and revised.
    Surveyed
  deriving (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving anyclass (NFData)

-- | By how much the first estimate for an instant is off.
data Errors = Errors
  { inflationError, unemploymentError :: !Double
  , outputError :: !Double
    -- ^ Relative to GDP. It distorts everything that is measured against GDP.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

-- | Errors that change slowly, so that a wrong picture can last for some months.
measurement :: Streams StdGen -> MSF Identity () Errors
measurement = mealy (const measure) . staffed

-- | How wrong the statistics office happens to be, for each of its surveys.
data Bureau = Bureau{prices, jobs, output :: !Wobble}
  deriving (Show, Generic)
  deriving anyclass (Keep)

staffed :: Streams StdGen -> Bureau
staffed gens =
  Bureau
    { prices = atRest gens.priceSurveyStream
    , jobs = atRest gens.jobSurveyStream
    , output = atRest gens.outputSurveyStream
    }

-- | One step of a 'measurement'.
measure :: Bureau -> (Errors, Bureau)
measure before =
  ( Errors{inflationError, unemploymentError, outputError}
  , Bureau{prices, jobs, output}
  )
  where
    (inflationError, prices) = signal 0.004 before.prices
    (unemploymentError, jobs) = signal 0.003 before.jobs
    (outputError, output) = signal 0.01 before.output
    signal = wobble timeStep 0.25

data Observation = Observation
  { truth :: !Report
    -- ^ The figures as they really are.
  , errors :: !Errors
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

-- | Given the approval of the government, if there are any polls.
observe :: Snapshot -> Errors -> Maybe Double -> Observation
observe x errors polls =
  Observation{truth = (publish x){approval = polls}, errors}

-- | Steps until the first estimate of prices and jobs is published.
monthly :: Int
monthly = stepsPerYear `div` 12

-- | Steps until the first estimate of output is published, and between revisions.
quarterly :: Int
quarterly = stepsPerYear `div` 4

{- | What is known by now, given all observations. Both lists start with the newest.

Where the figures for an instant are not published yet, the latest published ones
take their place.
-}
known :: Precision -> NonEmpty Observation -> NonEmpty Report
known Exact observations = fmap (.truth) observations
known Surveyed observations =
  NonEmpty.zipWith
    merge
    (fmap (.truth) observations)
    (NonEmpty.zip (late monthly) (late quarterly))
  where
    aged = NonEmpty.zip (0 :| [1 ..]) observations
    late lag = carry lag (fmap (estimate lag) aged)
    merge exact (month, quarter) =
      exact
        { inflation = month.inflation
        , unemployment = month.unemployment
        , outputGap = quarter.outputGap
        , publicDebt = quarter.publicDebt
        , deficit = quarter.deficit
        , publicInterest = quarter.publicInterest
        , firmDebt = quarter.firmDebt
        , publicStake = quarter.publicStake
        , workerIncomeShare = quarter.workerIncomeShare
        , workerWealthShare = quarter.workerWealthShare
        , currentAccount = quarter.currentAccount
        , landPrices = quarter.landPrices
        }

-- | The figures for an instant of the given age, as revised by now.
estimate :: Int -> (Int, Observation) -> Report
estimate lag (age, x) =
  exact
    { inflation = exact.inflation + remaining x.errors.inflationError
    , unemployment =
        max 0 (exact.unemployment + remaining x.errors.unemploymentError)
    , outputGap = (1 + exact.outputGap) * output - 1
    , publicDebt = exact.publicDebt / output
    , deficit = exact.deficit / output
    , publicInterest = exact.publicInterest / output
    , firmDebt = exact.firmDebt / output
    , publicStake = exact.publicStake / output
    , currentAccount = exact.currentAccount / output
    }
  where
    exact = x.truth
    output = exp (remaining x.errors.outputError)
    revisions = max 0 (age - lag) `div` quarterly
    -- Each revision removes half of the error.
    remaining e = e * 0.5 ^ revisions

-- | Replace the first elements by the one after them, or by the last one there is.
carry :: Int -> NonEmpty a -> NonEmpty a
carry n xs = case NonEmpty.drop n xs of
  x : rest -> NonEmpty.prependList (replicate n x) (x :| rest)
  [] -> NonEmpty.last xs <$ xs
