module CentralBank.HindsightSpec (test_hindsight) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Test.Falsify (Property, discard, gen)
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)

import CentralBank.Arbitrary
import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params (Params)
import CentralBank.Game
import CentralBank.Hindsight
import CentralBank.Random (Seed (..))
import CentralBank.Simulation (Scenario (..))
import CentralBank.Survey (Precision (..))

test_hindsight :: TestTree
test_hindsight =
  testGroup
    "CentralBank.Hindsight"
    [ testProperty "the forces on prices add up to inflation" $ do
        (q, x) <- somewhere
        let f = priceForces q x
        check "sum" (near 1e-9 x.flow.inflation (f.expectations + f.costs + f.imports + f.shortages + f.chance))
    , testProperty "what the government borrows, the others save" $ do
        (_, x) <- somewhere
        let b = balances x
        check "sum" (near 1e-9 b.governmentDeficit (b.workers + b.owners + b.firms + b.banks + b.foreigners))
    , testProperty "a player who changed nothing sees the own game in the replay" $ do
        g <- idleGame
        let replay = concat [[x | Running x <- xs] | (Unchanged, xs) <- replays (lookBack g)]
        check "same" (replay == reverse (toList (truth (lookBack g))))
    , testProperty "first sight is what the latest report said at that time" $ do
        g <- idleGame
        let shown = NonEmpty.scanl (\x _ -> advanceIdly x) (openingOf g) [1 .. 60 :: Int]
            final = NonEmpty.last shown
        case phase final of
          Over _ -> discard
          _ -> do
            let recalled = take 61 (toList (atFirstSight (lookBack final)))
            check "same" (recalled == reverse (map latestReport (toList shown)))
    ]
  where
    openingOf g = either (error . show) id (begin (setup g))

somewhere :: Property (Params, Snapshot)
somewhere = do
  g <- idleGame
  let xs = truth (lookBack g)
  (,) (setup g).scenario.params <$> gen (Gen.elem xs)

advanceIdly :: Game -> Game
advanceIdly g = case phase g of
  InMeeting _ -> advanceIdly (decide (inForce g) g)
  Reappointed _ -> advanceIdly (stay g)
  _ -> advance g

-- | Up to four years of a game in which the player does nothing.
idleGame :: Property Game
idleGame = do
  scenario <- gen genScenario
  seed <- gen (Gen.inRange (Range.inclusive (0, 1000000)))
  precision <- gen (Gen.elem (Exact :| [Surveyed]))
  ticks <- gen (Gen.inRange (Range.inclusive (0, 192)))
  g <-
    either
      (const discard)
      pure
      (begin (Setup scenario (Seed seed) Endless precision))
  let final = iterate advanceIdly g !! ticks
  case phase final of
    Over _ -> discard
    _ -> pure final
