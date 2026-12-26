-- | What the lean towards standard economics changes (docs/DESIGN.md §5.15).
module CentralBank.DoctrineSpec (test_doctrine) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import CentralBank.Countries (following)
import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params
import CentralBank.Economy.State (State (..))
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
    , testCase "endless deficits ruin public debt, but only where people mind" $ do
        let ends d = play (following d indebting) (Seed 0) (lavish (const True)) 25
        case reverse <$> ends (leaning 1) of
          Right (Collapsed why _ : _) -> why @?= BrokenDown DebtRepudiated
          _ -> assertFailure "nobody minds"
        case ends (leaning 1){riskPremium = 0} of
          Right outcomes -> maximum [(snapshotIn x).state.doubt | x <- outcomes] @?= 0
          Left why -> assertFailure (show why)
    , testCase "those who stop in time get away with it" $ do
        let worst limit =
              case play (following (leaning 1) indebting) (Seed 0) (lavish (< limit)) 25 of
                Right outcomes -> pure (maximum [(snapshotIn x).state.doubt | x <- outcomes])
                Left why -> assertFailure (show why)
        early <- worst 0.2
        late <- worst 0.9
        assertBool (show early) (early < 0.6)
        assertBool (show late) (late >= 1)
    ]
  where
    -- Otherwise people would rise against the inflation first.
    indebting =
      conventional{authority = ConsolidatedGovernment, regime = Unshakeable}
    snapshotIn = \case
      Running x -> x
      Collapsed _ x -> x
    -- Gives money away while doubt is bearable, then raises taxes. Interest rates fight
    -- the inflation, which would otherwise wipe out the debt.
    lavish bearable cal now seen =
      let usual = ruleOfThumb cal now seen
          carefree = maybe True (bearable . (.state.doubt)) seen
          Action{wishes} = usual
       in Action
            { policy = usual.policy
            , wishes =
                if carefree
                  then wishes{workerRelief = 0.06}
                  else wishes{taxRate = wishes.taxRate + 0.04}
            , appeal = silent
            }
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
