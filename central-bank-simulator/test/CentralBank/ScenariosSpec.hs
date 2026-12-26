-- | The qualitative behaviour promised in docs/DESIGN.md §6. Exact digits are not pinned.
module CentralBank.ScenariosSpec (test_scenarios) where

import Data.Functor.Identity (runIdentity)
import Data.MonadicStreamFunction (embed)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit
  ( Assertion
  , assertBool
  , assertFailure
  , testCase
  , testCaseSteps
  , (@?=)
  )

import CentralBank.Disturbance (Incident (..), IncidentKind (..))
import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params (Params (..), inflationTarget)
import CentralBank.Economy.State (State (..))
import CentralBank.Random (Seed (..))
import CentralBank.Scenarios
import CentralBank.Simulation

test_scenarios :: TestTree
test_scenarios =
  testGroup
    "CentralBank.Scenarios"
    [ testCase "left alone, the economy stays on its balanced-growth path for a century" $ do
        xs <- surviving conventional steady 100
        let off = maximum [max (abs (outputGap x)) (abs (x.flow.inflation - inflationTarget)) | x <- xs]
        assertBool (show off) (off < 1e-9)
    , testCaseSteps "rate-hike paradox" $ \step -> do
        [plain, concentrated, shared] <-
          traverse (\c -> surviving c (rateSchedule hike) 20) [conventional, concentratedWealth, sharedWealth]
        step "at first a hike lowers inflation everywhere"
        mapM_ (\xs -> at 3 xs >>= \x -> assertBool "below target" (x.flow.inflation < inflationTarget)) [plain, concentrated, shared]
        step "the slump is mildest where workers earn the interest"
        assertBool "ordered slumps" (trough plain < trough concentrated && trough concentrated < trough shared)
        step "and there prices end up highest"
        levels <- traverse (fmap (.state.priceLevel) . at 20) [plain, concentrated, shared]
        assertBool (show levels) (and (zipWith (<) levels (drop 1 levels)))
        assertBool "above the 2% trend" (last levels > exp (20 * inflationTarget))
    , testCaseSteps "debt boom and bust" $ \step -> do
        step "moderate rates cause recessions, not crises"
        held <- surviving fragile (raise 0.03) 20
        lifted <- surviving fragile (raise 0.06) 20
        assertBool "deeper with higher rates" (trough lifted < trough held)
        assertBool "lending continues" (all ((> 0.9) . (.flow.creditSupply)) (held <> lifted))
        step "a sharper hike breaks the banks and the regime"
        endsWith (Overthrown Coup) fragile (raise 0.07) 20
        step "reversing the hike at the first warning saves the country"
        _ <- surviving fragile rescue 20
        pure ()
    , testCase "in a supply crunch, a hike buys little disinflation at a high price" $ do
        held <- surviving supplyCrunch steady 10
        lifted <- surviving supplyCrunch (rateSchedule (\t -> if t >= 1.5 && t < 4 then 0.07 else 0.03)) 10
        calmer <- (-) <$> (inflationAt 2 held) <*> (inflationAt 2 lifted)
        assertBool ("disinflation " <> show calmer) (calmer > 0 && calmer < 0.015)
        assertBool "deeper slump" (trough lifted < trough held - 0.01)
        later <- (-) <$> inflationAt 10 lifted <*> inflationAt 10 held
        assertBool "inflation comes back" (later > 0.01)
    , testCaseSteps "austerity" $ \step -> do
        step "cutting the deficit in a slump raises the debt ratio"
        xs <- surviving austere steady 10
        ratio <- publicDebtRatio <$> at 10 xs
        assertBool (show ratio) (ratio > 1)
        assertBool "deep slump" (trough xs < -0.1)
        step "zero rates forever end in inflation and an assassination"
        endsWith (Overthrown Assassination) austere (raiseFrom 1 0) 60
    , testCase "a society that never revolts still loses the game when the economy breaks down" $ do
        let patient = austere{params = austere.params{socialFragility = 0}}
            -- Emergency lending keeps the credit boom going when reserves run out.
            lavish cal now seen =
              let action = raiseFrom 1 0 cal now seen
               in Action{policy = lending action.policy, wishes = action.wishes, appeal = silent}
        outcomes <- run patient lavish 200
        case [why | Collapsed why _ <- outcomes] of
          [BrokenDown _] -> pure ()
          other -> assertFailure (show other)
    , testCaseSteps "a run on the banks" $ \step -> do
        let rumoured = conventional{incidents = [Incident{kind = BankRumour, begins = 1, severity = 1.4}]}
            holding share help cal now seen =
              let action = steady cal now seen
               in Action{policy = help action.policy{bondShareTarget = share}, wishes = action.wishes, appeal = silent}
        step "scarce reserves make it worse"
        ample <- surviving rumoured (holding 0.5 id) 5
        usual <- surviving rumoured (holding 0.25 id) 5
        scarce <- surviving rumoured (holding 0.1 id) 5
        assertBool "ordered" (trough scarce < trough usual && trough usual < trough ample)
        step "emergency lending keeps the banks lending"
        helped <- surviving rumoured (holding 0.1 lending) 5
        assertBool "credit" (all ((> 0.99) . (.flow.creditSupply)) helped)
        assertBool "milder" (trough helped > trough scarce + 0.05)
    , testCase "emergency lending does not replace lost capital" $ do
        let helpful cal now seen =
              let action = raise 0.07 cal now seen
               in Action{policy = lending action.policy, wishes = action.wishes, appeal = silent}
        endsWith (Overthrown Coup) fragile helpful 20
    , testCase "guaranteed jobs bring down unemployment and cost little more than benefits" $ do
        let slump cal now seen = rateSchedule (\t -> if t < 1 then 0.03 else 0.06) cal now seen
            guaranteed cal now seen =
              let action = slump cal now seen
               in Action{policy = action.policy, wishes = action.wishes{jobGuarantee = 1}, appeal = silent}
        without <- surviving conventional slump 4 >>= at 3
        with <- surviving conventional guaranteed 4 >>= at 3
        assertBool (show (unemployment without, unemployment with)) (unemployment with < 0.025 && unemployment without > 0.08)
        assertBool "deficit" (with.flow.deficit / with.flow.nominalOutput < without.flow.deficit / without.flow.nominalOutput + 0.01)
    , testCase "after a collapse nothing changes any more" $
        case simulate austere (Seed 0) of
          Left problem -> assertFailure (show problem)
          Right game -> do
            let action = Action{policy = neutralPolicy{policyRate = 0}, wishes = FiscalInput 0 0 0 0 0 0 0, appeal = silent}
                outcomes = dropWhile isRunning (map (.outcome) (runIdentity (embed game (replicate (60 * stepsPerYear) action))))
            assertBool "collapses" (length outcomes > 1)
            assertBool "frozen" (and (zipWith (==) outcomes (drop 1 outcomes)))
    ]
  where
    lending :: PolicyInput -> PolicyInput
    lending p = p{emergencyLending = 1}
    hike t = if t < 1 then 0.03 else 0.05
    raise = raiseFrom 3
    raiseFrom start rate = rateSchedule (\t -> if t < start then 0.03 else rate)
    rescue cal now seen = rateSchedule (const rate) cal now seen
      where
        rate
          | now < 3 = 0.03
          | now >= 4.4 = 0.01
          | otherwise = 0.07
    inflationAt t = fmap (.flow.inflation) . at t
    isRunning (Running _) = True
    isRunning _ = False

trough :: [Snapshot] -> Double
trough = minimum . map outputGap

at :: Double -> [Snapshot] -> IO Snapshot
at t xs = case dropWhile ((< t - 1e-9) . (.time)) xs of
  x : _ -> pure x
  [] -> assertFailure ("the run ended before year " <> show t)

run :: Scenario -> Strategy -> Double -> IO [Outcome]
run scenario strategy years =
  either (assertFailure . show) pure (play scenario (Seed 0) strategy years)

surviving :: Scenario -> Strategy -> Double -> IO [Snapshot]
surviving scenario strategy years = do
  outcomes <- run scenario strategy years
  sequence
    [ case o of
        Running x -> pure x
        Collapsed why x -> assertFailure (show (why, x.time))
    | o <- outcomes
    ]

endsWith :: Collapse -> Scenario -> Strategy -> Double -> Assertion
endsWith expected scenario strategy years = do
  outcomes <- run scenario strategy years
  [why | Collapsed why _ <- outcomes] @?= [expected]
