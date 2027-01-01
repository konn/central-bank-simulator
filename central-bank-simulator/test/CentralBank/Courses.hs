-- | Arbitrary games, in which an arbitrary player has made arbitrary decisions.
module CentralBank.Courses (anyCourse, anyAction, anyPlayer) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Falsify (Property, discard, gen)
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Range qualified as Range

import CentralBank.Arbitrary
import CentralBank.Economy.Dynamics (Inputs (..))
import CentralBank.Game
import CentralBank.Random (Seed (..))
import CentralBank.Simulation
import CentralBank.Survey (Precision (..))

-- | Left at any moment, with extraordinary meetings and terms of office.
anyCourse :: Property Game
anyCourse = do
  scenario <- gen genScenario
  seed <- gen (Gen.inRange (Range.inclusive (0, 1000000)))
  tenure <- gen (Gen.elem (Endless :| [Terms]))
  precision <- gen (Gen.elem (Exact :| [Surveyed]))
  move <- anyPlayer
  steps <- gen (Gen.inRange (Range.inclusive (0 :: Int, 500)))
  quits <- gen (Gen.elem (False :| [True]))
  let leave = if quits then resign else id
  case begin (Setup scenario (Seed seed) tenure precision) of
    Right g | not (fallen g) -> pure (leave (foldl' (flip move) g [1 .. steps]))
    _ -> discard
  where
    fallen g = case phase g of
      Over _ -> True
      _ -> False

-- | What somebody does in the n-th moment of a game.
anyPlayer :: Property (Int -> Game -> Game)
anyPlayer = do
  first <- anyAction
  second <- anyAction
  calls <- gen (Gen.inRange (Range.inclusive (2 :: Int, 40)))
  stays <- gen (Gen.elem (True :| [False]))
  pure $ \n g -> case phase g of
    InMeeting _ -> decide (if even (n `div` 7) then first else second) g
    Underway
      | n `mod` calls == 0 -> callMeeting g
      | otherwise -> advance g
    Reappointed _ -> if stays then stay g else retire g
    Over _ -> g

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
