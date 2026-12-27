module CentralBank.BubbleSpec (test_bubble) where

import Data.Functor.Identity (runIdentity)
import Data.MonadicStreamFunction (embed)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import CentralBank.Bubble
import CentralBank.Disturbance
import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params (calibrate, neutralRate)
import CentralBank.Economy.State (State (..))
import CentralBank.Random (Seed (..), Streams (..), streams)
import CentralBank.Scenarios
import CentralBank.Simulation

test_bubble :: TestTree
test_bubble =
  testGroup
    "CentralBank.Bubble"
    [ testCase "bubbles need quiet times, and never begin under a predecessor" $ do
        buddingRate ordinary 5 0 @?= 0
        buddingRate ordinary (-1) 3 @?= 0
        assertBool "quiet" (buddingRate ordinary 5 2 > buddingRate ordinary 5 1)
        assertBool "later" (buddingRate ordinary 9 2 > buddingRate ordinary 5 2)
        buddingRate (uneventful ordinary) 5 2 @?= 0
    , testCase "bubbles burst sooner when they are old or money is dear" $
        case [x | Right (Running x : _) <- [play conventional (Seed 0) steady 0]] of
          x : _ -> do
            assertBool "age" (burstingRate 3 x > burstingRate 1 x)
            assertBool "rate" (burstingRate 1 (at 0.08 x) > burstingRate 1 (at neutralRate x))
          [] -> assertBool "no snapshot" False
    , testCase "a bubble leaves more debt behind, unless banks must hold more capital" $ do
        let swollen = conventional{incidents = [Incident{kind = Mania, begins = 0, severity = 1}]}
            debt scenario requirement =
              case play scenario (Seed 0) (demanding requirement) 3 of
                Right outcomes | Running x : _ <- reverse outcomes -> x.state.firmDebt / x.flow.nominalOutput
                _ -> 0
        assertBool "debt" (debt swollen 0.1 > debt conventional 0.1 + 0.03)
        assertBool "prudence" (debt swollen 0.16 < debt swollen 0.1)
    , testCase "the public cannot tell a harmless fad from the seed of a bubble" $ do
        visible Passing @?= visible Sprouting
        visible Withering @?= Nothing
    , testCase "every bubble sprouts from a fad of its own, some months ahead" $ do
        let courses = [stirring (Seed n) | n <- [1 .. 12]]
            began = [(t, x.fad, ys) | ys <- courses, (t, x) <- ys, x.turn == Swelling]
            fads ys = [x.fad | (_, x) <- ys, x.turn `elem` [Passing, Sprouting]]
        assertBool "some bubbles" (length began > 5)
        assertBool "most fads are harmless" (length (concatMap fads courses) > 2 * length began)
        and [fads ys == map Fad [0 .. length (fads ys) - 1] | ys <- courses] @?= True
        and
          [ any (\(s, y) -> y == Stir fad Sprouting && t - s > 0.2) ys
          | (t, fad, ys) <- began
          ]
          @?= True
    , testCase "only young bubbles settle, and only if banks must hold more capital" $ do
        let ends requirement =
              [ (x.turn, t - s)
              | n <- [1 .. 16]
              , let ys = stirringUnder requirement (Seed n)
              , (t, x) <- ys
              , x.turn `elem` [Bursting, Settling]
              , (s, y) <- ys
              , y == Stir x.fad Swelling
              ]
            settled requirement = [age | (Settling, age) <- ends requirement]
        settled 0.1 @?= []
        assertBool "some settle" (length (settled 0.16) > 2)
        assertBool "not all" (length (settled 0.16) < length (ends 0.16))
        assertBool "young" (maximum (settled 0.16) < 2)
    , testCase "people remember a burst bubble for years" $ do
        let courses = [stirring (Seed n) | n <- [1 .. 24]]
            rests =
              [ s - t
              | ys <- courses
              , (t, x) <- ys
              , x.turn == Bursting
              , (s, _) : _ <- [[y | y@(s, z) <- ys, s > t, z.turn == Sprouting]]
              ]
        assertBool "some come back" (length rests > 2)
        assertBool "not soon" (minimum rests >= waryYears - 1e-6)
    , testCase "without bubbles and escalation, events do not change as years go by" $ do
        let gaps v = zipWith (-) (drop 1 (moments v)) (moments v)
            moments v = [x.begins | x <- take 2000 (events v)]
            events v = randomIncidents True v 0 (streams (Seed 7)).incidentStream
            late f v = mean [f x | x <- take 1000 (drop 1000 (events v))]
            mean xs = sum xs / fromIntegral (length xs) :: Double
        assertBool "steady" (abs (mean (gaps (uneventful ordinary)) - 0.5) < 0.03)
        assertBool "more often" (mean (gaps ordinary) < 0.36)
        assertBool "harder" (late (.severity) ordinary > 1.2 * late (.severity) (uneventful ordinary))
    ]
  where
    -- Everything that becomes of fads within twenty years.
    stirring = stirringUnder 0.1
    stirringUnder requirement seed =
      either
        (const [])
        ( \machine ->
            concat
              ( zipWith
                  tell
                  [0 :: Int ..]
                  ( runIdentity
                      (embed machine (replicate 960 (action requirement)))
                  )
              )
        )
        (simulate world seed)
    tell n x = [(fromIntegral n / 48 :: Double, y) | y <- x.stirs]
    world = conventional{volatility = ordinary}
    action requirement =
      either
        (error . show)
        (\cal -> demanding requirement cal 0 Nothing)
        (calibrate world.params)
    at policyRate x =
      let Inputs{policy, fiscal, disturbance, outlook, markets, independence, habits} =
            x.inputs
       in x
            { inputs =
                Inputs
                  { policy = policy{policyRate}
                  , fiscal
                  , disturbance
                  , outlook
                  , markets
                  , independence
                  , habits
                  }
            }
            :: Snapshot
    demanding capitalRequirement cal now seen =
      let usual = steady cal now seen
       in Action
            { policy = usual.policy{capitalRequirement}
            , wishes = usual.wishes
            , appeal = silent
            }
