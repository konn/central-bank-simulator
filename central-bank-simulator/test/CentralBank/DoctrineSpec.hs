-- | What the lean towards standard economics changes (docs/DESIGN.md §5.15).
module CentralBank.DoctrineSpec (test_doctrine) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase)

import CentralBank.Countries (following)
import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params
import CentralBank.Fiscal
import CentralBank.Random (Seed (..))
import CentralBank.Scenarios
import CentralBank.Simulation

test_doctrine :: TestTree
test_doctrine =
  testGroup
    "Doctrine"
    [ testCase "a rate hike raises inflation at one end and lowers it at the other" $ do
        effects <- mapM (effectOn sharedWealth (rate 0.05)) degrees
        assertBool (show effects) (first effects > 0.01)
        assertBool (show effects) (last effects < -0.005)
        assertBool ("gradual: " <> show effects) (falling effects)
    , testCase "payments to households matter less, the more they expect to pay for them" $ do
        -- Everything but the forecasts, which at first add to the boom.
        effects <- mapM (effectOn conventional relief) [Doctrine x x x x 0 | x <- [0, 0.25, 0.5, 0.75, 1]]
        assertBool (show effects) (falling effects)
        assertBool (show effects) (last effects < 0.2 * first effects)
    , testCase "every item changes something on its own once public debt grows" $ do
        let alone =
              [ Doctrine 1 0 0 0 0
              , Doctrine 0 1 0 0 0
              , Doctrine 0 0 1 0 0
              , Doctrine 0 0 0 1 0
              , Doctrine 0 0 0 0 1
              ]
            course d =
              case play (following d conventional{authority = IndependentGovernment moderate{generosity = 0}, initialConfidence = 0.2}) (Seed 0) (rate 0.05) 6 of
                Right outcomes | Running x : _ <- reverse outcomes -> pure x.flow.inflation
                _ -> assertFailure "it should run"
        usual <- course (leaning 0)
        others <- mapM course alone
        assertBool (show (usual, others)) (all (\x -> abs (x - usual) > 1e-5) others)
    ]
  where
    degrees = map leaning [0, 0.25, 0.5, 0.75, 1]
    falling xs = and (zipWith (>=) xs (drop 1 xs))
    first = foldr const 0
    rate policyRate cal now seen =
      let usual = steady cal now seen
       in if now < 1
            then usual
            else
              Action
                { policy = neutralPolicy{policyRate}
                , wishes = usual.wishes
                , appeal = silent
                }
    relief cal now seen =
      let usual = steady cal now seen
       in Action
            { policy = usual.policy
            , wishes = usual.wishes{workerRelief = 0.016, ownerRelief = 0.004}
            , appeal = silent
            }
    -- Inflation after ten years, compared with the target.
    effectOn scenario strategy doctrine =
      case play (following doctrine scenario) (Seed 0) strategy 11 of
        Right outcomes
          | Running x : _ <- reverse outcomes ->
              pure (x.flow.inflation - inflationTarget)
        _ -> assertFailure "it should run"
