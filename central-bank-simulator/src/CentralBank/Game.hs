{-# LANGUAGE DeriveAnyClass #-}

{- | The progress of one game: time runs, and stops for policy meetings.

Everything here is pure. The user interface decides how fast to call 'advance'.
-}
module CentralBank.Game
  ( -- * Setup
    Setup (..)
  , Game
  , begin

    -- * Progress
  , Phase (..)
  , Occasion (..)
  , advance
  , decide
  , callMeeting

    -- * What the player can see
  , phase
  , inForce
  , standing
  , awaitingApproval
  , Approval (..)
  , latestReport
  , history
  , News (..)
  , news
  , setup
  , decisions

    -- * Calendar
  , ticksPerMeeting
  , approvalTicks
  , ticksUntilMeeting
  )
where

import Control.DeepSeq (NFData)
import Data.Functor.Identity (Identity)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.MonadicStreamFunction (MSF)
import GHC.Generics (Generic)

import CentralBank.Disturbance (Incident (..), IncidentKind)
import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params
import CentralBank.Random (Seed)
import CentralBank.Report
import CentralBank.Simulation
import CentralBank.Stepping (step)

data Setup = Setup
  { scenario :: !Scenario
  , seed :: !Seed
  }
  deriving (Show, Eq, Generic)

data Phase
  = -- | Time stands still until the player decides.
    InMeeting !Occasion
  | Underway
  | Over !Collapse
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

-- | Why a meeting is held.
data Occasion
  = Inaugural
  | Regular
  | -- | The player asked for it.
    Extraordinary
  | -- | Social unrest reached a new level.
    Alarmed !Alarm
  | -- | Something happened that may call for a reaction.
    Prompted !IncidentKind
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

-- | More support for the banks, which takes effect only once it is approved.
data Approval = Approval
  { level :: !Double
    -- ^ The requested value of 'CentralBank.Economy.Dynamics.bankSupport'.
  , due :: !Int
    -- ^ In ticks since the player took office.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

data News = News
  { time :: !Double
  , event :: !Event
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

data Game = Game
  { setup :: !Setup
  , machine :: !(MSF Identity Action Outcome)
  , tick :: !Int
    -- ^ Time in steps since the player took office. Negative before that.
  , phase :: !Phase
  , inForce :: !Action
  , awaitingApproval :: !(Maybe Approval)
  , alerted :: !Alarm
    -- ^ The level of unrest that has already caused a meeting.
  , ahead :: [Incident]
    -- ^ What is going to happen. Lazy, because it may be endless.
  , current :: !Snapshot
  , reports :: !(NonEmpty Report)
    -- ^ Newest first.
  , news :: ![News]
  , decisions :: ![(Int, Action)]
  }

{- | Games are equal if they have the same setup and the player did the same.

The hidden signal function cannot be compared, but it is determined by these.
-}
instance Eq Game where
  a == b = key a == key b
    where
      key x =
        ( (x.setup, x.tick, x.phase)
        , (x.inForce, x.awaitingApproval, x.decisions)
        )

setup :: Game -> Setup
setup g = g.setup

phase :: Game -> Phase
phase g = g.phase

-- | The settings that currently apply.
inForce :: Game -> Action
inForce g = g.inForce

{- | The decision that changes nothing: the settings in force, and a request that is
still waiting for approval.
-}
standing :: Game -> Action
standing g =
  maybe id (\request -> withSupport request.level) g.awaitingApproval g.inForce

awaitingApproval :: Game -> Maybe Approval
awaitingApproval g = g.awaitingApproval

latestReport :: Game -> Report
latestReport g = NonEmpty.head g.reports

-- | All reports so far, newest first.
history :: Game -> NonEmpty Report
history g = g.reports

-- | Newest first.
news :: Game -> [News]
news g = g.news

-- | Every decision with the tick at which it was made, newest first.
decisions :: Game -> [(Int, Action)]
decisions g = g.decisions

-- | Eight regular meetings a year.
ticksPerMeeting :: Int
ticksPerMeeting = stepsPerYear `div` 8

-- | More support for the banks is approved after two regular meetings (§7).
approvalTicks :: Int
approvalTicks = 2 * ticksPerMeeting

ticksUntilMeeting :: Game -> Int
ticksUntilMeeting g = ticksPerMeeting - g.tick `mod` ticksPerMeeting

{- | Open the first meeting of a new game. The years before it have passed under a
predecessor who left every instrument at its neutral setting.
-}
begin :: Setup -> Either CalibrationError Game
begin chosen = do
  cal <- calibrate chosen.scenario.params
  start <- simulate chosen.scenario chosen.seed
  let neutral =
        Action{policy = neutralPolicy, wishes = neutralFiscal cal}
      (outcome, machine) = step start neutral
      current = snapshotOf outcome
      -- The predecessor passes every meeting without changes.
      idle g = case g.phase of
        InMeeting _ -> g{phase = Underway}
        _ -> g
      inherited =
        foldl' (\g _ -> idle (advance g)) opening [1 .. lead]
      opening =
        Game
          { setup = chosen
          , machine
          , tick = -lead
          , phase = case outcome of
              Running _ -> Underway
              Collapsed why _ -> Over why
          , inForce = neutral
          , awaitingApproval = Nothing
          , alerted = Quiet
          , ahead =
              dropWhile
                ((<= current.time) . (.begins))
                (incidentsOf chosen.scenario chosen.seed)
          , current
          , reports = publish current :| []
          , news = []
          , decisions = []
          }
  pure
    ( if isOver inherited
        then inherited
        else inherited{phase = InMeeting Inaugural}
    )
  where
    lead = chosen.scenario.priorYears * stepsPerYear
    isOver g = case g.phase of
      Over _ -> True
      _ -> False

snapshotOf :: Outcome -> Snapshot
snapshotOf (Running x) = x
snapshotOf (Collapsed _ x) = x

-- | Let one time step pass, unless a meeting is being held or the game is over.
advance :: Game -> Game
advance g = case g.phase of
  Underway -> case outcome of
    Running _ ->
      seen
        { phase = maybe Underway InMeeting occasion
        , alerted = if alarm > g.alerted then alarm else relaxed
        , reports = NonEmpty.cons (publish now) g.reports
        }
    -- The last sound snapshot is already on record.
    Collapsed why _ -> g{machine, tick, phase = Over why}
  _ -> g
  where
    tick = g.tick + 1
    approved = case g.awaitingApproval of
      Just request | request.due <= tick -> Just request
      _ -> Nothing
    applied =
      maybe g.inForce (\request -> withSupport request.level g.inForce) approved
    (outcome, machine) = step g.machine applied
    now = snapshotOf outcome
    seen =
      g
        { machine
        , tick
        , inForce = applied
        , awaitingApproval =
            maybe g.awaitingApproval (const Nothing) approved
        , ahead = later
        , current = now
        , news =
            [ News{time = now.time, event}
            | event <-
                [AlarmRaised alarm | alarm > g.alerted]
                  <> map (Happened . (.kind)) struck
                  <> happenings
                    g.setup.scenario.authority
                    g.setup.scenario.shocks
                    g.current
                    now
            ]
              <> g.news
        }
    (struck, later) = span ((<= now.time) . (.begins)) g.ahead
    alarm = alarmOf (unrest now)
    -- Unrest has to calm down clearly before the same alarm can ring again.
    relaxed = min g.alerted (alarmOf (unrest now + 0.1))
    occasion
      | alarm > g.alerted = Just (Alarmed alarm)
      | x : _ <- struck = Just (Prompted x.kind)
      | tick `mod` ticksPerMeeting == 0 = Just Regular
      | otherwise = Nothing

-- | Interrupt the course of time for an extraordinary meeting.
callMeeting :: Game -> Game
callMeeting g = case g.phase of
  Underway -> g{phase = InMeeting Extraordinary}
  _ -> g

{- | Conclude the meeting. Has no effect outside of meetings.

Everything applies at once, except for an increase of the support for the
banks, which has to be approved first.
-}
decide :: Action -> Game -> Game
decide wanted g = case g.phase of
  InMeeting _ ->
    g
      { phase = Underway
      , inForce = withSupport (min asked granted) wanted
      , awaitingApproval =
          if asked > granted then Just (request g.awaitingApproval) else Nothing
      , decisions = (g.tick, wanted) : g.decisions
      }
  _ -> g
  where
    asked = wanted.wishes.bankSupport
    granted = g.inForce.wishes.bankSupport
    request = \case
      -- Asking for no more than before does not restart the procedure.
      Just earlier
        | asked <= earlier.level ->
            Approval{level = asked, due = earlier.due}
      _ -> Approval{level = asked, due = g.tick + approvalTicks}

withSupport :: Double -> Action -> Action
withSupport level action =
  action{wishes = wishes{bankSupport = level}}
  where
    wishes :: FiscalInput
    wishes = action.wishes
