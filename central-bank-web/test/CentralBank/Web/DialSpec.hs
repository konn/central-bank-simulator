module CentralBank.Web.DialSpec (test_dial) where

import Control.Monad (unless)
import Test.Falsify (gen, testFailed)
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)

import CentralBank.Economy.Dynamics (FiscalInput (..), neutralPolicy)
import CentralBank.Simulation (Action (..))
import CentralBank.Web.Dial

test_dial :: TestTree
test_dial =
  testGroup
    "CentralBank.Web.Dial"
    [ testProperty "a dial shows what it was turned to, within its range" $ do
        dial <- anyDial
        wanted <- anyValue
        let range = rangeOf dial
            expected = max range.lowest (min range.highest wanted)
            shown = reading dial (turn dial wanted start)
        unless (abs (shown - expected) < 1e-9) (testFailed (show (dial, wanted, shown)))
    , testProperty "turning one dial leaves the others alone" $ do
        dial <- anyDial
        other <- anyDial
        wanted <- anyValue
        unless (dial == other || reading other (turn dial wanted start) == reading other start) $
          testFailed (show (dial, other))
    ]
  where
    start =
      Action
        { policy = neutralPolicy
        , wishes = FiscalInput 0.2 0.25 0.01 0.02 1 0 0
        }
    anyDial = gen (Gen.inRange (Range.enum (minBound, maxBound)))
    anyValue =
      fromIntegral <$> gen (Gen.inRange (Range.inclusive (-50, 150 :: Int)))
