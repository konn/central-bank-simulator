module CentralBank.Web.View.AxisSpec (test_axis) where

import Control.Monad (unless)
import Test.Falsify (gen, testFailed)
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)

import CentralBank.Web.View.Axis

test_axis :: TestTree
test_axis =
  testGroup
    "CentralBank.Web.View.Axis"
    [ testProperty "a few grid lines enclose the interval" $ do
        lo <- hundredths (-5000) 5000
        size <- hundredths 1 20000
        let hi = lo + size
            rows = gridLines lo hi
            slack = 1e-6 * size
        unless
          ( length rows `elem` [2 .. 7]
              && minimum rows <= lo + slack
              && maximum rows >= hi - slack
          )
          (testFailed (show (lo, hi, rows)))
    ]
  where
    hundredths a b =
      (/ 100) . fromIntegral
        <$> gen (Gen.inRange (Range.inclusive (a, b :: Int)))
