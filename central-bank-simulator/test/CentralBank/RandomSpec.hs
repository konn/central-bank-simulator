module CentralBank.RandomSpec (test_random) where

import Data.Bits ((.|.))
import Data.Functor.Identity (runIdentity)
import Data.MonadicStreamFunction (embed)
import Data.Word (Word64)
import Numeric (showHex)
import System.Random (RandomGen (genWord64), StdGen)
import System.Random.SplitMix qualified as SplitMix
import Test.Falsify (gen)
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)
import Test.Tasty.HUnit (assertBool, testCase)

import CentralBank.Arbitrary
import CentralBank.Keep
import CentralBank.Random

test_random :: TestTree
test_random =
  testGroup
    "CentralBank.Random"
    [ testProperty "a fluctuation with zero deviation is identically zero" $ do
        seed <- gen (Gen.inRange (Range.inclusive (0, 1000000)))
        check "all zero" (all (== 0) (sample 0 100 (Seed seed)))
    , testCase "fluctuations have the requested long-run mean and deviation" $ do
        let xs = sample 0.01 200000 (Seed 1)
            count = fromIntegral (length xs)
            mean = sum xs / count
            deviation = sqrt (sum [(x - mean) ^ (2 :: Int) | x <- xs] / count)
        assertBool ("mean " <> show mean) (abs mean < 0.001)
        assertBool ("deviation " <> show deviation) (abs (deviation - 0.01) < 0.001)
    , testProperty "a generator that an earlier version kept goes on" $ do
        seed <- gen (Gen.inRange (Range.inclusive (0, maxBound :: Word64)))
        gamma <- gen (Gen.inRange (Range.inclusive (0, maxBound :: Word64)))
        let odd' = gamma .|. 1
            kept = Text ("splitmix:" <> showHex seed (':' : showHex odd' ""))
            former = SplitMix.nextWord64 (SplitMix.seedSMGen seed odd')
            present = genWord64 <$> (recallAll kept :: Maybe StdGen)
        check "the same number" ((== Just (fst former)) (fst <$> present))
        check "and the same afterwards" ((== Just kept) (keep <$> (recallAll kept :: Maybe StdGen)))
    ]
  where
    sample deviation n seed =
      runIdentity $
        embed
          ( ornsteinUhlenbeck
              (1 / 48)
              0.5
              deviation
              (streams seed).pricingStream
          )
          (replicate n ())
