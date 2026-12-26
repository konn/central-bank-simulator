module CentralBank.ReplaySpec (test_replay) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Falsify (Property, discard, gen)
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)

import CentralBank.Arbitrary
import CentralBank.Economy.Dynamics (Inputs (..))
import CentralBank.Game
import CentralBank.Random (Seed (..))
import CentralBank.Replay
import CentralBank.Simulation
import CentralBank.Survey (Precision (..))

test_replay :: TestTree
test_replay =
  testGroup
    "CentralBank.Replay"
    [ testProperty "retrace (setup g) (courseOf g) == Just g" $ do
        g <- anyCourse
        check "same game" (retrace (setup g) (courseOf g) == Just g)
        check
          "same statistics"
          (fmap history (retrace (setup g) (courseOf g)) == Just (history g))
    , testProperty "amend (changes a b) a == b" $ do
        a <- anyAction
        b <- anyAction
        check "same settings" (amend (changes a b) a == b)
        check "no change" (null (changes a a))
    , testProperty "a course that skips a meeting is refused" $ do
        g <- anyCourse
        let course = courseOf g
        case course.decisions of
          first : _ : later ->
            check
              "refused"
              (retrace (setup g) course{decisions = first : later} /= Just g)
          _ -> discard
    ]

-- | Left at any moment, with extraordinary meetings and terms of office.
anyCourse :: Property Game
anyCourse = do
  scenario <- gen genScenario
  seed <- gen (Gen.inRange (Range.inclusive (0, 1000000)))
  tenure <- gen (Gen.elem (Endless :| [Terms]))
  precision <- gen (Gen.elem (Exact :| [Surveyed]))
  steps <- gen (Gen.inRange (Range.inclusive (0 :: Int, 500)))
  first <- anyAction
  second <- anyAction
  calls <- gen (Gen.inRange (Range.inclusive (2 :: Int, 40)))
  quits <- gen (Gen.elem (False :| [True]))
  stays <- gen (Gen.elem (True :| [False]))
  let move n g = case phase g of
        InMeeting _ -> decide (if even (n `div` 7) then first else second) g
        Underway
          | n `mod` calls == 0 -> callMeeting g
          | otherwise -> advance g
        Reappointed _ -> if stays then stay g else retire g
        Over _ -> g
      leave = if quits then resign else id
  case begin (Setup scenario (Seed seed) tenure precision) of
    Right g | not (fallen g) -> pure (leave (foldl' (flip move) g [1 .. steps]))
    _ -> discard
  where
    fallen g = case phase g of
      Over _ -> True
      _ -> False

anyAction :: Property Action
anyAction = do
  x <- gen genInputs
  asked <- gen (Gen.elem (appealing x.fiscal :| [silent]))
  pledging <- gen (Gen.elem (False :| [True]))
  pure
    Action
      { policy = x.policy
      , wishes = x.fiscal
      , appeal = asked{pledging} :: Appeal
      }
