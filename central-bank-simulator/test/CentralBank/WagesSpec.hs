module CentralBank.WagesSpec (test_wages) where

import Data.Functor.Identity (runIdentity)
import Data.MonadicStreamFunction (embed)
import Test.Falsify (gen)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import CentralBank.Arbitrary
import CentralBank.Countries (organising)
import CentralBank.Disturbance
import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params (calibrate)
import CentralBank.Economy.State (State (..))
import CentralBank.Random (Seed (..), Streams (..), streams)
import CentralBank.Scenarios
import CentralBank.Simulation
import CentralBank.Wages

test_wages :: TestTree
test_wages =
  testGroup
    "CentralBank.Wages"
    [ testProperty "a wave speeds up wages, and nothing else at that moment" $ do
        (params, cal) <- genCalibrated
        s <- gen (genNearbyState cal)
        inputs <- gen genInputs
        push <- gen (between 0 0.03)
        let with wagePush =
              flows params cal inputs{disturbance = inputs.disturbance{wagePush}} s
            (pushed, usual) = (with push, with 0)
        check "wages" (near 1e-9 (pushed.wageGrowth - usual.wageGrowth) push)
        check "prices" (pushed.inflation == usual.inflation)
        check "output" (pushed.realOutput == usual.realOutput)
    , testCase "older games have no waves" $ do
        let quiet x = and [null y.rallies | n <- [1 .. 10], y <- course x (Seed n)]
        quiet world @?= True
        quiet (organising world{volatility = uneventful ordinary}) @?= True
        quiet (organising world) @?= False
    , testCase "most signs come to nothing, and every wave goes through its stages" $ do
        let told = [concatMap (.rallies) (course (organising world) (Seed n)) | n <- [1 .. 40]]
            count stage = length (filter (== stage) (concat told))
            follows = \case
              Stirring -> [Stirring, Spreading]
              Spreading -> [Raging, Settling]
              Raging -> [Settling]
              Settling -> [Stirring, Spreading]
            ordered xs = and (zipWith (\x y -> y `elem` follows x) xs (drop 1 xs))
        assertBool "some spread" (count Spreading > 3)
        assertBool "most do not" (count Stirring > 2 * count Spreading)
        assertBool "in order" (all ordered told)
        assertBool "signs first" (all ((`elem` [[], [Stirring]]) . take 1) told)
    , testCase "prices drive a wave, and trust holds it back" $ do
        x <- snapshot
        let base = pressure (hot 0.05 0.5 x)
        assertBool "prices" (base > pressure (hot 0.02 0.5 x))
        assertBool "trust" (base > pressure (hot 0.05 1 x))
    , testProperty "public work does not make workers scarce, but other jobs do" $ do
        (params, cal) <- genCalibrated
        s <- gen (genNearbyState cal)
        inputs <- gen genInputs
        guaranteed <- gen (between 0 1)
        more <- gen (between 0 0.05)
        let x = Snapshot{time = 0, inputs, state = s, flow = flows params cal inputs s, banksResolved = False}
            serving = x{flow = x.flow{guaranteedShare = guaranteed}}
            busier = x{flow = x.flow{employmentRate = x.flow.employmentRate + more}}
        check "public work" (pressure serving == pressure x)
        check "other jobs" (pressure busier >= pressure x)
    , testCase "even the strongest wave ends, but not at once" $ do
        x <- snapshot
        let strengths =
              map
                (momentumOf . (.effect))
                (runIdentity (embed waving [(t, Just (hot 0.05 0 x), False) | t <- times 30]))
            lasting = takeWhile (> 0) (dropWhile (<= 0) strengths)
        assertBool "high" (maximum strengths > 0.4 && maximum strengths <= 1)
        assertBool "years" (length lasting > 2 * stepsPerYear)
        assertBool "ends" (length lasting < 15 * stepsPerYear)
    , testCase "no wave begins under a predecessor, in a bubble, or while prices race" $ do
        x <- snapshot
        let stagesOf inputs = concatMap (.stages) (runIdentity (embed waving inputs))
            usual = hot 0.05 0 x
        stagesOf [(t - 30, Just usual, False) | t <- times 30] @?= []
        stagesOf [(t, Just usual, True) | t <- times 30] @?= []
        stagesOf [(t, Just (hot 0.07 0 x), False) | t <- times 30] @?= []
        assertBool "otherwise" (not (null (stagesOf [(t, Just usual, False) | t <- times 30])))
    ]
  where
    waving = wave timeStep ordinary (streams (Seed 1)).wageStream
    world = conventional{volatility = ordinary}
    times :: Int -> [Double]
    times years = [fromIntegral n * timeStep | n <- [0 .. years * stepsPerYear]]
    snapshot =
      case play conventional (Seed 0) steady 0 of
        Right (Running x : _) -> pure x
        _ -> assertFailure "no snapshot"
    hot :: Double -> Double -> Snapshot -> Snapshot
    hot inflation priceTrust x =
      x{flow = x.flow{inflation}, state = x.state{priceTrust}}
    -- Twenty years of doing nothing.
    course scenario seed =
      either (error . show) id $ do
        cal <- calibrate scenario.params
        machine <- simulate scenario seed
        pure
          (runIdentity (embed machine (replicate 960 (steady cal 0 Nothing))))
