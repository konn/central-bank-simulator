module CentralBank.FiscalSpec (test_fiscal) where

import Data.Foldable (for_)
import Data.Functor.Identity (runIdentity)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.MonadicStreamFunction (embed)
import Test.Falsify (gen)
import Test.Falsify.Generator qualified as Gen
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import CentralBank.Arbitrary
import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params
import CentralBank.Economy.State (State (..))
import CentralBank.Fiscal hiding (govern)
import CentralBank.Random
import CentralBank.Scenarios (conventional)
import CentralBank.Simulation

test_fiscal :: TestTree
test_fiscal =
  testGroup
    "CentralBank.Fiscal"
    [ testProperty "a consolidated government does exactly what the player asks" $ do
        wanted <- gen genInputs
        check
          "wishes granted"
          (decided ConsolidatedGovernment 1 wanted.fiscal silent == (wanted.fiscal <$ calmYears))
    , testProperty "an independent government ignores the player" $ do
        a <- gen genInputs
        b <- gen genInputs
        let independent x = decided (IndependentGovernment moderate) 1 x.fiscal (appealing x.fiscal)
        check "same decisions" (independent a == independent b)
    , testProperty "without a request, a persuadable government acts like an independent one" $ do
        let settled authority = map (.spendingShare) (decisions authority 1 silent)
        check "same" (settled (PersuadableGovernment moderate) == settled (IndependentGovernment moderate))
    , testCase "it meets a request partly, slowly, and not at all without trust" $ do
        let asking = Appeal{askedSpending = Just 0.23, askedTaxes = Just (usual.taxRate - 0.02), askedBankSupport = Nothing, pledging = False}
            course level = map fst (govern 0 (PersuadableGovernment moderate{generosity = 0}) 1 [x{flow = x.flow{trust = level}} :: Snapshot | x <- calmYears] asking)
            trusted = course 0.8
            persuaded = persuasion unattached 0.8
            granted = [(x.spendingShare - 0.2) / 0.03 | x <- trusted]
        assertBool "partly" (abs (last granted - persuaded) < 1e-6 && persuaded < 1)
        assertBool "slowly" (and (zipWith (<=) granted (drop 1 granted)) && granted !! 24 < 0.8 * persuaded)
        assertBool "never beyond the level asked for" (all ((<= 0.23) . (.spendingShare)) trusted)
        assertBool "taxes, too" ((last trusted).taxRate < usual.taxRate - 0.01)
        assertBool "not without trust" (all ((< 1e-12) . abs . subtract 0.2 . (.spendingShare)) (course 0.3))
    , testCase "asking for what the government does anyway changes nothing" $ do
        let same = Appeal{askedSpending = Just 0.2, askedTaxes = Just usual.taxRate, askedBankSupport = Just 1, pledging = False}
            course appeal = decisions (PersuadableGovernment moderate{generosity = 0}) 1 appeal
        course same @?= course silent
    , testProperty "relief is never certain" $ do
        generosity <- gen (between 0 100)
        check "at most 90%" $
          all ((<= 0.9) . reliefProbability moderate{generosity}) (take 1 calmYears)
    , testCase "relief becomes likelier with unemployment, and unlikelier with inflation" $ do
        let chance adjust = map (reliefProbability moderate . adjust) (take 1 calmYears)
            slump x = x{flow = x.flow{employmentRate = 0.85}} :: Snapshot
            boom x = x{flow = x.flow{inflation = 0.05}} :: Snapshot
        assertBool "slump" (chance slump > chance id)
        assertBool "inflation" (chance boom < chance id)
    , testCase "in calm times relief is enacted in about one budget out of ten" $ do
        let started = sum [length (changes (decisions (IndependentGovernment moderate) seed anything)) | seed <- [1 .. 200]]
            budgets = 200 * 19 :: Double
            frequency = fromIntegral started / budgets
        assertBool (show frequency) (frequency > 0.07 && frequency < 0.13)
    , testCase "a government without generosity never enacts relief" $
        sum [length (changes (decisions (IndependentGovernment moderate{generosity = 0}) seed anything)) | seed <- [1 .. 20]]
          @?= 0
    , testCase "governments fall more often in hard times" $ do
        let falls years = sum [reforms (govern 1 (IndependentGovernment moderate) seed years anything) | seed <- [1 .. 100]]
            slump = [x{flow = x.flow{employmentRate = 0.85}} | x <- calmYears] :: [Snapshot]
            riots = [x{state = x.state{jobUnrest = 0.5}} | x <- calmYears] :: [Snapshot]
            -- A hundred countries with ten elections each.
            perElection n = fromIntegral n / 1000 :: Double
        assertBool (show (falls calmYears)) (abs (perElection (falls calmYears) - 0.08) < 0.02)
        assertBool (show (falls slump)) (abs (perElection (falls slump) - 0.28) < 0.04)
        assertBool (show (falls riots)) (abs (perElection (falls riots) - 0.83) < 0.05)
    , testCase "a new government is never the old one, and carries out its platform" $ do
        let course = govern 20 (IndependentGovernment moderate) 5 calmYears anything
            changed = [(x.time, new, input) | (x, (_, old), (input, new)) <- zip3 (drop 1 calmYears) course (drop 1 course), old /= new]
        -- The turnover is so high that no government survives an election.
        [t | (t, _, _) <- changed] @?= [1.5, 3.5 .. 19.5]
        for_ changed $ \(_, new, input) ->
          Just input.investmentSupport @?= fmap ((.investmentPolicy) . platformOf) new
    , testProperty "the voters can choose any other party, and nobody else" $ do
        current <- gen (Gen.elem (minBound :| [succ minBound .. maxBound]))
        x <- gen (Gen.elem (NonEmpty.fromList calmYears))
        check "candidates" (map fst (successors current x) == filter (/= current) [minBound .. maxBound])
        check "chances" (all ((> 0) . snd) (successors current x))
    ]
  where
    usual = either (error . show) neutralFiscal (calibrate baseline)
    anything = silent
    ignored = FiscalInput 0 0 0 0 0 0 0
    decisions authority seed = decided authority seed ignored
    decided authority seed wishes appeal =
      map fst (course' 0 authority seed calmYears wishes appeal)
    govern turnover authority seed years =
      course' turnover authority seed years ignored
    course' turnover authority seed years wishes appeal =
      case calibrate baseline of
        Left problem -> error (show problem)
        Right cal ->
          map (\(decision, party, _) -> (decision, party)) . runIdentity $
            embed
              (fiscal authority turnover 0 cal (streams (Seed seed)))
              [ (seen, wishes, appeal, unattached)
              | (seen, _) <- zip (Nothing : map Just years) years
              ]
    -- Moments at which the budget became more expensive.
    changes xs = [() | (x, y) <- zip xs (drop 1 xs), cost y > cost x + 1e-9]
    reforms course =
      length
        [() | ((_, old), (_, new)) <- zip course (drop 1 course), old /= new]
    cost x = x.workerRelief + x.ownerRelief - x.taxRate

-- | Twenty uneventful years.
calmYears :: [Snapshot]
calmYears =
  [ x
  | Right outcomes <- [play conventional (Seed 0) steady 20]
  , Running x <- outcomes
  ]
