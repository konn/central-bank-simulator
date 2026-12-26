module CentralBank.Web.DialSpec (test_dial) where

import Control.Monad (unless)
import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Test.Falsify (gen, testFailed)
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import CentralBank.Economy.Dynamics (FiscalInput (..), neutralPolicy)
import CentralBank.Simulation (Action (..), silent)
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
    , testProperty "a request names a level within the range, and can be withdrawn" $ do
        dial <- gen (Gen.elem (Spending :| [Tax, BankSupport]))
        wanted <- anyValue
        let range = rangeOf dial
            made = ask dial (Just wanted) start
        unless (fmap (\x -> abs (x - max range.lowest (min range.highest wanted)) < 1e-9) (asked dial made) == Just True) $
          testFailed (show (dial, wanted, made))
        unless (ask dial Nothing made == start && turn PolicyRate (reading PolicyRate made) made == made) $
          testFailed (show (dial, made))
    , testCase "only countries that trade have a currency to manage" $ do
        for_ [minBound ..] $ \mandate -> do
          assertBool "with trade" (ForeignExchange `elem` dialsFor True mandate)
          filter (/= ForeignExchange) (dialsFor True mandate) @?= dialsFor False mandate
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
        , appeal = silent
        }
    anyDial = gen (Gen.inRange (Range.enum (minBound, maxBound)))
    anyValue =
      fromIntegral <$> gen (Gen.inRange (Range.inclusive (-50, 150 :: Int)))
