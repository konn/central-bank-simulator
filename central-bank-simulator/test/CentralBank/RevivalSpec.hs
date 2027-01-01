{-# LANGUAGE BlockArguments #-}

module CentralBank.RevivalSpec (test_revival) where

import Data.Foldable (for_)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Test.Falsify (Gen, Property, discard, gen)
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import CentralBank.Arbitrary
import CentralBank.Countries
import CentralBank.Courses
import CentralBank.Disturbance (ordinary)
import CentralBank.Economy
import CentralBank.Economy.Dynamics (Flows (..))
import CentralBank.Economy.Params (calibrate)
import CentralBank.Economy.State (State (..))
import CentralBank.Game
import CentralBank.Keep
import CentralBank.Random (Seed (..))
import CentralBank.Replay
import CentralBank.Report (Report (..))
import CentralBank.Revival
import CentralBank.Scenarios (ruleOfThumb)
import CentralBank.Simulation (Scenario (..))
import CentralBank.Survey (Precision (..))

test_revival :: TestTree
test_revival =
  testGroup
    "CentralBank.Revival"
    [ testProperty "a game that was kept goes on as if it had never been left" $ do
        g <- unfinished
        move <- anyPlayer
        steps <- gen (Gen.inRange (Range.inclusive (0 :: Int, 300)))
        case revive (setup g) (factsOf g) (preserve True g) of
          Just (Intact, h) ->
            for_ (zip (onwards move steps g) (onwards move steps h)) \(a, b) -> do
              check
                ("same state: " <> take 400 (show (differences "" (preserve True a) (preserve True b))))
                (preserve True a == preserve True b)
              check "same decisions" (decisions a == decisions b)
              check "same phase" (phase a == phase b)
              check "same report" (latestReport a == latestReport b)
          _ -> check "intact" False
    , testProperty "whatever is missing, the game can go on" $ do
        g <- unfinished
        kept <- maybe discard (gen . damaged) (preserve True g)
        move <- anyPlayer
        case revive (setup g) (factsOf g) (Just kept) of
          Nothing -> check "revived" (not (sound (newest g)))
          Just (_, h) -> do
            check "the time is the same" (elapsed h == elapsed g)
            check "the balance sheet holds" (balanced h)
            check "it goes on" (all balanced (take 100 (iterate (move 1) h)))
    , testProperty "the published statistics are enough" $ do
        g <- unfinished
        case revive (setup g) (factsOf g) Nothing of
          Nothing -> check "revived" False
          Just (how, h) -> do
            check "estimated" (how == Estimated)
            check "the balance sheet holds" (balanced h)
            let (before, after) = (latestReport g, latestReport h)
                close f = abs (f before - f after) <= 1e-6
            check "trust" (close (.trust))
            check "unrest" (all close [(.unrestOverBanks), (.unrestOverPrices), (.unrestOverJobs)])
            check "policy" (all close [(.policyRate), (.exchangeRate), (.debtCredit)])
    , testCase "the estimate is close to the truth" do
        let errors f =
              sort
                [ abs (f (newest g) - f (newest h))
                | country <- [minBound .. maxBound]
                , seed <- [1 .. 4]
                , Just g <- [fiveYears country seed]
                , Just (_, h) <- [revive (setup g) (factsOf g) Nothing]
                ]
            median xs = xs !! (length xs `div` 2)
        assertBool "inflation" (median (errors (.flow.inflation)) < 0.01)
        assertBool "unemployment" (median (errors unemployment) < 0.02)
        assertBool "public debt" (median (errors publicDebtRatio) < 0.04)
        assertBool "capital" (median (errors (\x -> x.state.capital / x.state.labourForce)) < 0.06)
    , testProperty "games that are over need no state" $ do
        g <- anyCourse
        case phase g of
          Over _ -> do
            check "not kept" (preserve True g == Nothing)
            check "not revived" (null (fst <$> revive (setup g) (factsOf g) Nothing))
          _ -> discard
    , testProperty "the state of a later version is not touched" $ do
        g <- unfinished
        let kept = Record (Map.singleton "version" (keep (version + 1)))
        check "refused" (null (fst <$> revive (setup g) (factsOf g) (Just kept)))
      -- New names may be added to the list. If one is gone, the revival needs a conversion.
    , testCase "the names in the players' browsers are still the same" $ do
        known <- readFile "test/golden/kept-names.txt"
        unlines names @?= known
    ]
  where
    balanced g = case phase g of
      Over _ -> True
      _ -> abs (balanceSheetError (newest g)) < 1e-6
    newest = NonEmpty.head . snapshots
    fiveYears country seed =
      case begin
        ( Setup
            (trading (sandbox country CentralBankOnly ordinary Overthrowable))
            (Seed seed)
            Endless
            Surveyed
        ) of
        Left _ -> Nothing
        Right g -> go g
      where
        go g = case phase g of
          Over _ -> Nothing
          InMeeting _ -> go (decide (byRule g) g)
          _ | elapsed g >= 5 * stepsPerYear -> Just g
          _ -> go (advance g)
    byRule g =
      either
        (const (standing g))
        (\cal -> ruleOfThumb cal (newest g).time (Just (newest g)))
        (calibrate (setup g).scenario.params)
    onwards move steps g = scanl (flip move) g [1 .. steps]
    differences
      :: String
      -> Maybe Value
      -> Maybe Value
      -> [(String, Maybe Value, Maybe Value)]
    differences place a b = case (a, b) of
      (Just (Record xs), Just (Record ys)) ->
        concat
          [ differences (place <> "." <> name) (Just x) (Map.lookup name ys)
          | (name, x) <- Map.toList xs
          ]
      (Just (List xs), Just (List ys))
        | length xs == length ys ->
            concat
              ( zipWith
                  (\x y -> differences (place <> "*") (Just x) (Just y))
                  xs
                  ys
              )
      _ -> [(place, a, b) | a /= b]

unfinished :: Property Game
unfinished = do
  g <- anyCourse
  case phase g of
    Over _ -> discard
    _ -> pure g

-- | One report per month, as the browsers keep them.
factsOf :: Game -> Facts
factsOf g =
  Facts
    { course = courseOf g
    , published = latest :| filter monthly earlier
    , past = []
    }
  where
    latest :| earlier = history g
    monthly x = (round (x.time * 48) :: Int) `mod` 4 == 0

-- | Some fields are missing, at any depth, and some make no sense.
damaged :: Value -> Gen Value
damaged = \case
  Record entries ->
    Record . Map.fromList . concat <$> traverse spoiled (Map.toList entries)
  x -> pure x
  where
    spoiled (name, x)
      | name == "version" = pure [(name, x)]
      | otherwise = do
          fate <- Gen.inRange (Range.inclusive (0 :: Int, 9))
          case fate of
            8 -> pure []
            9 -> pure [(name, Text "nonsense")]
            _ -> (\y -> [(name, y)]) <$> damaged x
