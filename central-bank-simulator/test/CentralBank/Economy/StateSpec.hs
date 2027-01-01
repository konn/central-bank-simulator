module CentralBank.Economy.StateSpec (test_state) where

import Test.Falsify (gen)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)

import CentralBank.Arbitrary
import CentralBank.Economy.State

test_state :: TestTree
test_state =
  testGroup
    "CentralBank.Economy.State"
    [ testProperty "rungeKutta4 solves dx/dt = k x with fifth-order local error" $ do
        rate <- gen (between (-1) 1)
        h <- gen (between 0.01 0.1)
        let stepped = rungeKutta4 h (fmap (rate *)) (pure 1 :: State Double)
            bound = (abs rate * h) ^ (5 :: Int) / 60 + 1e-14
        check (show stepped) (all (\x -> abs (x - exp (rate * h)) <= bound) stepped)
    ]
