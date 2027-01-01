{-# LANGUAGE DeriveAnyClass #-}

{- | How the experience of a country changes its nature (docs/DESIGN.md §5.20).

Crises leave marks quickly, and quiet years undo them slowly. In between, nothing changes,
so that two countries in the same state can differ because of their past.
-}
module CentralBank.Habits
  ( accustom
  , severity
  , comfort

    -- * The hidden state
  , Experience (..)
  , inexperienced
  , live
  )
where

import Data.Functor.Identity (Identity)
import Data.MonadicStreamFunction (MSF, mealy)
import GHC.Generics (Generic)

import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params
import CentralBank.Economy.State (State (..))
import CentralBank.Keep (Keep)

{- | The habits at every instant, given the time and the state just before.

What a country is like when the player takes office comes from the years before that. So
the crisis that a predecessor leaves behind makes no further marks, unless it gets worse.
-}
accustom :: Params -> MSF Identity (Double, Maybe Snapshot) Habits
accustom q = mealy (live q) inexperienced

data Experience = Experience
  { habits :: !Habits
  , known :: !Habits
    -- ^ How bad a crisis people are used to, by the habit that it would shape.
  }
  deriving (Show, Generic)
  deriving anyclass (Keep)

inexperienced :: Experience
inexperienced = Experience{habits = unshaped, known = unshaped}

-- | One step of 'accustom'.
live :: Params -> (Double, Maybe Snapshot) -> Experience -> (Habits, Experience)
live q (now, seen) before = case seen of
  Nothing -> (old, before)
  Just x
    | now <= 0 -> (old, before{known = habitsOf (severity q x)})
    | otherwise ->
        let known =
              habitsOf
                ( \habit ->
                    min (degreeOf habit before.known) (severity q x habit)
                )
            new =
              habitsOf
                ( \habit ->
                    move
                      (pace (`degreeOf` known) x habit)
                      (degreeOf habit old)
                )
         in (new, Experience{habits = new, known})
  where
    old = before.habits
    -- Per year, and positive towards the upper limit.
    pace known x habit
      | hurt > 0 = scarred habit * max 0 (hurt - known habit)
      | otherwise = -(signum (scarred habit) * comfort q x habit)
      where
        hurt = severity q x habit
    move speed degree =
      degree
        + (1 - exp (-(timeStep * abs speed))) * (signum speed - degree)

-- | How much of a mark a year of the worst crisis leaves. It makes firms less bold.
scarred :: Habit -> Double
scarred = \case
  Boldness -> -1
  Alertness -> 2 / 3
  Flightiness -> 2 / 3
  Brittleness -> 2 / 3

-- | How bad the crisis is that shapes a habit, from 0 to 1.
severity :: Params -> Snapshot -> Habit -> Double
severity q x = \case
  Boldness ->
    clip $
      maximum
        [ (0.95 - x.flow.creditSupply) / 0.3
        , (unemployment x - 0.09) / 0.06
        , -(x.inputs.disturbance.exuberance + 0.5)
        ]
  Alertness
    -- Where nobody looks ahead, nobody learns it.
    | q.doctrine.foresight > 0 -> clip ((abs (surprise x) - 0.03) / 0.05)
  Flightiness
    | q.openness > 0 ->
        clip (max (1 - 2 * cover q x) ((dearness x - 0.15) / 0.3))
  Brittleness -> clip ((unrest x - 0.1) / 0.4)
  _ -> 0
  where
    clip = max 0 . min 1

-- | How fast good times undo the marks of a crisis, per year. For boldness they mean quiet
-- business and cheap money, which breed carelessness. Society forgets last.
comfort :: Params -> Snapshot -> Habit -> Double
comfort q x = \case
  Boldness
    | x.flow.creditSupply > 0.99
    , unemployment x < 0.08
    , abs (surprise x) < 0.03 ->
        (1 + max 0 (min 1 ((neutralRate - x.inputs.policy.policyRate) / 0.03)))
          / 8
  Alertness
    | q.doctrine.foresight > 0
    , abs (surprise x) < 0.015 ->
        1 / 8
  Flightiness
    | q.openness > 0, cover q x > 0.75, abs (dearness x) < 0.1 -> 1 / 7
  Brittleness | unrest x < 0.02 -> 1 / 10
  _ -> 0

surprise, dearness :: Snapshot -> Double
surprise x = x.flow.inflation - inflationTarget
-- How weak the currency is.
dearness x = log x.flow.realExchangeRate

-- | Foreign reserves relative to the usual ones.
cover :: Params -> Snapshot -> Double
cover q x =
  x.state.foreignReserves / (q.initialForeignReserves * x.flow.nominalOutput)
