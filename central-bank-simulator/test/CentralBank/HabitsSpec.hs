module CentralBank.HabitsSpec (test_habits) where

import Data.Foldable (for_)
import Data.Functor.Identity (runIdentity)
import Data.MonadicStreamFunction (embed)
import Test.Falsify (discard, gen)
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import CentralBank.Arbitrary
import CentralBank.Countries (trading)
import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params
import CentralBank.Economy.State (State (..))
import CentralBank.Habits hiding (Experience (..))
import CentralBank.Random (Seed (..))
import CentralBank.Report (Event (..), happenings)
import CentralBank.Scenarios (conventional)
import CentralBank.Simulation

test_habits :: TestTree
test_habits =
  testGroup
    "CentralBank.Habits"
    [ testProperty "habits begin with the player, stay in bounds, and only if experience matters" $ do
        scenario <- gen genScenario
        moves <- gen genMoves
        seed <- gen (Gen.inRange (Range.inclusive (0, 1000000)))
        case play scenario (Seed seed) (halfYearly moves) 12 of
          Left _ -> discard
          Right outcomes ->
            for_ [x | Running x <- outcomes] $ \x -> do
              let degrees = [degreeOf h x.inputs.habits | h <- habits]
              check "in bounds" (all ((<= 1) . abs) degrees)
              check
                "unshaped"
                ( (scenario.learning && x.time > 0)
                    || x.inputs.habits == unshaped
                )
    , testCase "good times change habits, but not the balanced path" $ do
        let world = trading conventional
        fixed <- run world
        changing <- run world{learning = True}
        assertBool "bold" ((last changing).inputs.habits.boldness > 0.5)
        assertBool "resilient" ((last changing).inputs.habits.brittleness < -0.5)
        for_ (zip fixed changing) $ \(x, y) ->
          assertBool "same course" (abs (x.flow.inflation - y.flow.inflation) < 1e-6 && abs (outputGap x - outputGap y) < 1e-6)
    , testCase "crises leave marks quickly, and good times undo them slowly" $ do
        x <- normal
        let after = degreeOf Brittleness . lived x
            crisis = (1, unrestful 0.6 x)
        assertBool "scarred" (after [crisis] > 0.4)
        assertBool "still scarred" (after [crisis, (1, x)] > 0.25)
        assertBool "healed" (after [crisis, (6, x)] < 0)
        -- Neither good nor bad.
        after [crisis, (5, unrestful 0.05 x)] @?= after [crisis]
    , testCase "the crisis of a predecessor leaves no further marks, unless it gets worse" $ do
        x <- normal
        let inherited = degreeOf Brittleness . lived (unrestful 0.4 x)
        inherited [(3, unrestful 0.4 x)] @?= 0
        assertBool "worse" (inherited [(3, unrestful 0.5 x)] > 0)
        -- What has been overcome counts again.
        assertBool "relapse" (inherited [(1, unrestful 0.05 x), (1, unrestful 0.4 x)] > 0)
    , testCase "every change is news once" $ do
        x <- normal
        let at degree = x{inputs = x.inputs{habits = habitsOf (const degree)}}
            told a b = happenings conventional.authority [] (at a) (at b)
        told 0.4 0.5 @?= [Changed h True | h <- habits]
        told 0.5 0.6 @?= []
        told 0.6 0.4 @?= []
        told (-0.4) (-0.6) @?= [Changed h False | h <- habits]
    ]
  where
    habits = [minBound .. maxBound]
    run world =
      either (assertFailure . show) pure $
        (\outcomes -> [x | Running x <- outcomes])
          <$> play world (Seed 1) steady 20
    normal = last <$> run (trading conventional)
    -- The habits, given how things were when the player took office, and then for how long.
    lived before situations =
      last
        ( runIdentity
            ( embed
                (accustom (opened baseline))
                ( (0, Just before)
                    : zip
                      [fromIntegral n * timeStep | n <- [1 :: Int ..]]
                      (concatMap lasting situations)
                )
            )
        )
    lasting (years, x) = replicate (years * stepsPerYear) (Just x)
    unrestful level x = x{state = s{jobUnrest = level}}
      where
        s = x.state
