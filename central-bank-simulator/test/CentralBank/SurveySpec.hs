module CentralBank.SurveySpec (test_survey) where

import Data.Foldable (toList)
import Data.Functor.Identity (runIdentity)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.MonadicStreamFunction (embed)
import Test.Falsify (Property, discard, gen)
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)

import CentralBank.Arbitrary
import CentralBank.Economy
import CentralBank.Random (Seed (..), streams)
import CentralBank.Report
import CentralBank.Simulation
import CentralBank.Survey

test_survey :: TestTree
test_survey =
  testGroup
    "CentralBank.Survey"
    [ testProperty "exact statistics are the published state itself, and the polls" $ do
        xs <- observations
        let polled x = (publish x.snapshot){approval = x.polls}
        check "same" (known Exact xs == fmap polled xs)
    , testProperty "the polls are never late or wrong" $ do
        xs <- observations
        check "same" (fmap (.approval) (known Surveyed xs) == fmap (.polls) xs)
    , testProperty "figures that need no survey are always exact" $ do
        xs <- observations
        let prompt x =
              ([x.time, x.policyRate, x.longRate, x.loanRate, x.capitalAdequacy, x.creditSupply, x.trust, x.unrestOverBanks, x.unrestOverPrices, x.unrestOverJobs, x.debtCredit], (x.alarm, x.debtAlarm))
        check "same" (fmap prompt (known Surveyed xs) == fmap prompt (known Exact xs))
    , testProperty "the alarm follows from the published levels of unrest" $ do
        xs <- observations
        let agrees x = x.alarm == alarmOf (x.unrestOverBanks + x.unrestOverPrices + x.unrestOverJobs)
        check "agrees" (all agrees (known Surveyed xs))
    , testProperty "nothing hints at figures that are not published yet" $ do
        xs <- observations
        let seen = NonEmpty.head (known Surveyed xs)
            close f x y = abs (f x - f y) <= 1e-12
        case NonEmpty.nonEmpty (NonEmpty.drop monthly xs) of
          Nothing -> discard
          Just past -> do
            let first = NonEmpty.head past
            check "prices" $
              close (.inflation) seen (publish first.snapshot){inflation = (publish first.snapshot).inflation + first.errors.inflationError}
    , testProperty "every revision halves the error" $ do
        xs <- observations
        let gap = zip (toList (known Surveyed xs)) (toList (known Exact xs))
            off = [x.inflation - y.inflation | (x, y) <- gap]
            initial = [x.errors.inflationError | x <- toList xs]
            expected = [e * 0.5 ^ ((age - monthly) `div` quarterly) | (age, e) <- drop monthly (zip [0 ..] initial)]
        check "halved" (and (zipWith (near 1e-9) (drop monthly off) expected))
    ]

-- | Up to three years of an arbitrary game, newest first.
observations :: Property (NonEmpty Observation)
observations = do
  scenario <- gen genScenario
  seed <-
    Seed . fromIntegral
      <$> gen (Gen.inRange (Range.inclusive (0, 1000000 :: Int)))
  ticks <- gen (Gen.inRange (Range.inclusive (1, 144)))
  -- What the polls say here does not depend on the course of events.
  let polls = map (Just . (/ 150) . fromIntegral) [0 .. ticks]
      errors =
        runIdentity (embed (measurement (streams seed)) (replicate ticks ()))
  case play
    scenario
    seed
    steady
    (fromIntegral ticks / fromIntegral stepsPerYear) of
    Left _ -> discard
    Right outcomes ->
      maybe discard pure . NonEmpty.nonEmpty . reverse $
        zipWith3 Observation [x | Running x <- outcomes] errors polls
