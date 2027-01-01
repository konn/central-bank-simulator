{-# LANGUAGE DeriveAnyClass #-}

{- | The progress of one game: time runs, and stops for policy meetings.

Everything here is pure. The user interface decides how fast to call 'advance'.
-}
module CentralBank.Game
  ( -- * Setup
    Setup (..)
  , Tenure (..)
  , Game
  , begin

    -- * Progress
  , Phase (..)
  , Occasion (..)
  , Ending (..)
  , advance
  , decide
  , callMeeting
  , stay
  , retire
  , resign
  , autopilot

    -- * What the player can see
  , phase
  , inForce
  , standing
  , customary
  , awaitingApproval
  , Approval (..)
  , latestReport
  , history
  , News (..)
  , news
  , setup
  , decisions

    -- * What the player cannot see
  , observations
  , snapshots
  , stirs

    -- * What outlives the program
  , Memory (..)
  , Position (..)
  , Desk (..)
  , Gossip (..)
  , Agenda (..)
  , memorise
  , relive
  , bargainers
  , customaryFor

    -- * Calendar
  , ticksPerMeeting
  , approvalTicks
  , elapsed
  , ticksUntilMeeting

    -- * Terms of office
  , yearsPerTerm
  , currentTerm
  , ticksUntilTermEnds
  , renewalChance
  , rulers
  , relations
  , rapport
  )
where

import Control.DeepSeq (NFData)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (isJust)
import GHC.Generics (Generic)
import System.Random.SplitMix (nextDouble)

import CentralBank.Bubble (Craze (..), Fad, Fever, Stir (..), visible)
import CentralBank.Council
import CentralBank.Disturbance
  ( Chronicle
  , Incident (..)
  , IncidentKind
  , Noise
  , Volatility (..)
  )
import CentralBank.Economy
import CentralBank.Economy.Dynamics hiding (Habits)
import CentralBank.Economy.Params
import CentralBank.Economy.State (State (..))
import CentralBank.Fiscal
import CentralBank.Foresight (Forum)
import CentralBank.Glimpse
import CentralBank.Habits (Experience)
import CentralBank.Keep (Keep)
import CentralBank.Markets (Trading)
import CentralBank.Random
import CentralBank.Report
import CentralBank.Simulation
import CentralBank.Survey
import CentralBank.Wages (Movement, Stage (..))

data Setup = Setup
  { scenario :: !Scenario
  , seed :: !Seed
  , tenure :: !Tenure
  , precision :: !Precision
  }
  deriving (Show, Eq, Generic)

-- | How long the player may govern.
data Tenure
  = -- | Forever, for free experiments.
    Endless
  | -- | Until the end of a term, unless reappointed (docs/DESIGN.md §8.4).
    Terms
  deriving (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving anyclass (NFData)

data Phase
  = -- | Time stands still until the player decides.
    InMeeting !Occasion
  | Underway
  | -- | The term is over, and the player may stay for another one. The meeting that is
    -- due is held after that.
    Reappointed !Occasion
  | Over !Ending
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

data Ending
  = Defeated !Collapse
  | -- | Not reappointed at the end of a term.
    Dismissed
  | -- | The player declined another term.
    Retired
  | -- | The player gave up before the end of a term.
    Resigned
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

-- | Why a meeting is held.
data Occasion
  = Inaugural
  | Regular
  | -- | The player asked for it.
    Extraordinary
  | -- | Social unrest reached a new level.
    Alarmed !Alarm
  | -- | Doubt about public debt reached a new level.
    Mistrusted !Alarm
  | -- | Something happened that may call for a reaction.
    Prompted !IncidentKind
  | -- | A bubble began or ended.
    Gripped !Fad !Craze
  | -- | A wave of wage demands has spread, or reached its height.
    Pressed !Stage
  | -- | Another party came to power.
    Reformed !Party
  | -- | The government demands something in the council before the budget (§5.19).
    Consulted !Claim
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

-- | More support for the banks, which takes effect only once it is approved.
data Approval = Approval
  { level :: !Double
    -- ^ The requested value of 'CentralBank.Economy.Dynamics.bankSupport'.
  , due :: !Int
    -- ^ In ticks since the player took office.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

data News = News
  { time :: !Double
  , event :: !Event
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

data Game = Game
  { setup :: !Setup
  , calibration :: !Calibration
  , nation :: !Nation
  , bureau :: !Bureau
    -- ^ The statistics office.
  , mood :: !Wobble
    -- ^ How suspicious people happen to be.
  , tick :: !Int
    -- ^ Time in steps since the player took office. Negative before that.
  , phase :: !Phase
  , inForce :: !Action
  , customary :: !Action
  , awaitingApproval :: !(Maybe Approval)
  , alerted :: !Alarm
    -- ^ The level of unrest that has already caused a meeting.
  , mistrusted :: !Alarm
    -- ^ The same for doubt about public debt.
  , current :: !Snapshot
  , rulers :: !(Maybe Party)
  , relations :: !(Maybe Relations)
    -- ^ 'Nothing' unless governor and government bargain.
  , observations :: !(NonEmpty Observation)
    -- ^ Newest first.
  , snapshots :: !(NonEmpty Snapshot)
    -- ^ The same instants, but only those since the program runs. Newest first.
  , news :: ![News]
  , stirs :: ![(Double, Stir)]
    -- ^ Newest first.
  , decisions :: ![(Int, Action)]
  }

-- | Games are equal if they have the same setup and the player did the same.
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

-- | Neutral settings, as a yardstick.
customary :: Game -> Action
customary g = g.customary

awaitingApproval :: Game -> Maybe Approval
awaitingApproval g = g.awaitingApproval

-- | Who runs the government. 'Nothing' if the player does.
rulers :: Game -> Maybe Party
rulers g = g.rulers

{- | How governor and government get on. 'Nothing' if neither can press the other, or
only the governor can.
-}
relations :: Game -> Maybe Relations
relations g = g.relations

-- | The same, as it matters for requests and for the reappointment.
rapport :: Game -> Rapport
rapport g = maybe unattached rapportOf g.relations

latestReport :: Game -> Report
latestReport g = NonEmpty.head (history g)

{- | What is known by now about every instant so far, newest first. Later revisions
change the older reports, too.
-}
history :: Game -> NonEmpty Report
history g = known g.setup.precision g.observations

-- | The true course of events, newest first. Only for "CentralBank.Hindsight".
observations :: Game -> NonEmpty Observation
observations g = g.observations

-- | Everything about the instants since the game was opened, newest first. Only for
-- "CentralBank.Hindsight".
snapshots :: Game -> NonEmpty Snapshot
snapshots g = g.snapshots

-- | What really became of every fad, newest first. Only for "CentralBank.Hindsight".
stirs :: Game -> [(Double, Stir)]
stirs g = g.stirs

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

-- | Ticks since the player took office.
elapsed :: Game -> Int
elapsed g = g.tick

ticksUntilMeeting :: Game -> Int
ticksUntilMeeting g = ticksPerMeeting - g.tick `mod` ticksPerMeeting

yearsPerTerm :: Int
yearsPerTerm = 5

ticksPerTerm :: Int
ticksPerTerm = yearsPerTerm * stepsPerYear

-- | Counted from one. A term includes the moment at which it ends, until the player
-- agrees to another one. 'Nothing' without terms.
currentTerm :: Game -> Maybe Int
currentTerm g = case g.setup.tenure of
  Endless -> Nothing
  Terms -> Just (max 1 (if expired then full else full + 1))
  where
    (full, rest) = g.tick `divMod` ticksPerTerm
    expired =
      rest == 0 && case g.phase of
        Reappointed _ -> True
        Over _ -> True
        _ -> False

ticksUntilTermEnds :: Game -> Maybe Int
ticksUntilTermEnds g =
  (\term -> term * ticksPerTerm - g.tick) <$> currentTerm g

{- | The probability of being reappointed if the term ended now (§8.4, §5.19). It depends
only on what everybody knows. No government can get rid of a governor whom the people
trust.
-}
renewalChance :: Rapport -> Report -> Double
renewalChance between x
  | x.alarm == Emergency = 0
  | otherwise = earned + between.credit * earned * (1 - earned)
  where
    earned = min 1 (between.regard * x.trust / 0.8)

{- | Open the first meeting of a new game. The years before it have passed under a
predecessor, who may have ruined the country.
-}
begin :: Setup -> Either CalibrationError Game
begin chosen = do
  cal <- calibrate chosen.scenario.params
  let inherit t = predecessor chosen.scenario cal t Nothing
      timeOf n = fromIntegral n * timeStep
      founding = inherit (timeOf (-lead))
      (World{outcome, rulers = governing}, nation) =
        evolve
          chosen.scenario
          cal
          (founding, unattached)
          (settle chosen.scenario chosen.seed cal)
      current = snapshotOf outcome
      (errors, bureau) = measure (staffed (streams chosen.seed))
      -- The predecessor passes every meeting without changes.
      idle g = case g.phase of
        InMeeting _ -> g{phase = Underway}
        _ -> g
      inherited =
        foldl'
          (\g n -> idle (advance g{inForce = inherit (timeOf n)}))
          opening
          [1 - lead .. 0]
      opening =
        Game
          { setup = chosen
          , calibration = cal
          , nation
          , bureau
          , mood = atRest (streams chosen.seed).moodStream
          , tick = -lead
          , phase = case outcome of
              Running _ -> Underway
              Collapsed why _ -> Over (Defeated why)
          , inForce = founding
          , customary = customaryFor cal
          , awaitingApproval = Nothing
          , alerted = Quiet
          , mistrusted = Quiet
          , current
          , rulers = governing
          , relations = bargainers chosen.scenario
          , observations =
              observe
                current
                errors
                (polled current (bargainers chosen.scenario))
                :| []
          , snapshots = current :| []
          , news = []
          , stirs = []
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

-- | How governor and government get on at first, if they bargain at all.
bargainers :: Scenario -> Maybe Relations
bargainers scenario = case scenario.authority of
  BargainingGovernment _ ->
    Just
      strangers
        { rumour = if scenario.gossiping then Just unsuspected else Nothing
        }
  _ -> Nothing

{- | What would happen until the given tick if a strategy governed instead of the player, and
decided at every instant. The government reacts to it as it would in a game.
-}
autopilot :: Setup -> Strategy -> Int -> Either CalibrationError [Outcome]
autopilot chosen strategy final = do
  cal <- calibrate chosen.scenario.params
  g <- begin chosen{tenure = Endless}
  let next x =
        advance
          x
            { phase = Underway
            , inForce =
                strategy
                  cal
                  (fromIntegral (x.tick + 1) * timeStep)
                  (Just x.current)
            }
      later x = case x.phase of
        Over (Defeated why) -> [Collapsed why x.current]
        _
          | x.tick >= final -> []
          | otherwise -> outcomeOf (next x)
      outcomeOf x = case x.phase of
        Over (Defeated _) -> later x
        _ -> Running x.current : later x
  pure
    ( reverse (map Running (NonEmpty.toList g.snapshots))
        <> later g
    )

-- | What the opinion polls say about the government.
polled :: Snapshot -> Maybe Relations -> Maybe Double
polled x = fmap (approval (turnoverProbability x))

snapshotOf :: Outcome -> Snapshot
snapshotOf (Running x) = x
snapshotOf (Collapsed _ x) = x

-- | Let one time step pass, unless a meeting is being held or the game is over.
advance :: Game -> Game
advance g = case g.phase of
  Underway -> case outcome of
    Running _ ->
      seen
        { phase = case occasion of
            Nothing -> Underway
            Just why
              | not termEnds -> InMeeting why
              | fortunate -> Reappointed why
              | otherwise -> Over Dismissed
        , alerted = standingAlarm g.alerted (unrest now)
        , mistrusted = standingAlarm g.mistrusted now.state.doubt
        , bureau
        , mood = mood'
        , observations = observed (polled now between)
        , snapshots = NonEmpty.cons now g.snapshots
        }
    -- The last sound snapshot is already on record.
    Collapsed why _ -> g{nation, tick, phase = Over (Defeated why)}
  _ -> g
  where
    tick = g.tick + 1
    approved = case g.awaitingApproval of
      Just request | request.due <= tick -> Just request
      _ -> Nothing
    applied =
      maybe g.inForce (\request -> withSupport request.level g.inForce) approved
    ( World{outcome, rulers = governing, stirs = stirring, rallies, favours, struck}
      , nation
      ) =
      evolve g.setup.scenario g.calibration (applied, rapport g) g.nation
    (errors, bureau) = measure g.bureau
    (mood, mood') = wobble timeStep 0.5 1 g.mood
    now = snapshotOf outcome
    observed support =
      NonEmpty.cons (observe now errors support) g.observations
    reform = if governing == g.rulers then Nothing else governing
    (between, turns) = case (g.relations, governing) of
      (Just old, Just party)
        | tick > 0 ->
            let figures =
                  NonEmpty.head (known g.setup.precision (observed Nothing))
                (new, happened) =
                  proceed
                    Moment
                      { tick
                      , party
                      , elected = isJust reform
                      , honeymoon = g.setup.scenario.honeymoon
                      , voting =
                          g.setup.scenario.volatility.politicalTurnover > 0
                            && electionWithinYear now.time
                      , policy = applied.policy
                      , book = bookRate figures.inflation figures.unemployment
                      , band =
                          bookBand
                            g.setup.scenario.debatable
                            figures.inflation
                            figures.unemployment
                      , trust = now.flow.trust
                      , risk = turnoverProbability now
                      , inflation = figures.inflation
                      , unemployment = figures.unemployment
                      , mood
                      , conceded = favours
                      }
                    old
             in (Just new, happened)
      _ -> (g.relations, [])
    -- Terms end on the day of a regular meeting.
    termEnds =
      g.setup.tenure == Terms && tick > 0 && tick `mod` ticksPerTerm == 0
    fortunate =
      luckOfTerm g.setup.seed (tick `div` ticksPerTerm)
        < renewalChance (maybe unattached rapportOf between) (publish now)
    seen =
      g
        { nation
        , tick
        , inForce = applied
        , awaitingApproval =
            maybe g.awaitingApproval (const Nothing) approved
        , current = now
        , rulers = governing
        , relations = between
        , news =
            [ News{time = now.time, event}
            | event <-
                [AlarmRaised alarm | alarm > g.alerted]
                  <> [DebtDoubted doubt | doubt > g.mistrusted]
                  <> map GovernmentFormed (toList reform)
                  <> map Negotiated turns
                  <> map (uncurry Raving) crazes
                  <> map Rallied rallies
                  <> map (Happened . (.kind)) struck
                  <> filter
                    (not . (isJust reform &&) . aboutTaxes)
                    ( happenings
                        g.setup.scenario.authority
                        g.setup.scenario.shocks
                        g.current
                        now
                    )
            ]
              <> g.news
        , stirs = map (now.time,) (reverse stirring) <> g.stirs
        }
    crazes = [(x.fad, craze) | x <- stirring, Just craze <- [visible x.turn]]
    alarm = alarmOf (unrest now)
    doubt = alarmOf now.state.doubt
    occasion
      | alarm > g.alerted = Just (Alarmed alarm)
      | doubt > g.mistrusted = Just (Mistrusted doubt)
      | Just party <- reform = Just (Reformed party)
      | (fad, craze) : _ <-
          filter ((`elem` [Began, Burst, Settled]) . snd) crazes =
          Just (Gripped fad craze)
      | stage : _ <- filter (`elem` [Spreading, Raging]) rallies =
          Just (Pressed stage)
      | x : _ <- struck = Just (Prompted x.kind)
      | claim : _ <- [claim | Demanded claim <- turns] = Just (Consulted claim)
      | tick `mod` ticksPerMeeting == 0 = Just Regular
      | otherwise = Nothing

{- | The alarm that has rung, given the one before and the present level. Things have to
calm down clearly before the same alarm can ring again.
-}
standingAlarm :: Alarm -> Double -> Alarm
standingAlarm before level
  | alarmOf level > before = alarmOf level
  | otherwise = min before (alarmOf (level + 0.1))

-- | The tax policy of a new government is neither relief nor its end.
aboutTaxes :: Event -> Bool
aboutTaxes = \case
  ReliefEnacted TaxCut _ -> True
  ReliefExpired TaxCut -> True
  _ -> False

-- | A number in [0, 1) that decides about the reappointment after the given term.
luckOfTerm :: Seed -> Int -> Double
luckOfTerm seed term =
  fst
    ( iterate (nextDouble . snd) (nextDouble (streams seed).renewalStream)
        !! (term - 1)
    )

-- | Accept another term, and open the meeting that is due.
stay :: Game -> Game
stay g = case g.phase of
  Reappointed why -> g{phase = InMeeting why}
  _ -> g

-- | Decline another term, which ends the game in honour.
retire :: Game -> Game
retire g = case g.phase of
  Reappointed _ -> g{phase = Over Retired}
  _ -> g

{- | Leave office at once. Nobody can dismiss a governor within a term (§5.19), but the
governor may go at any time. At the end of a term, this is the same as to 'retire'.
-}
resign :: Game -> Game
resign g = case g.phase of
  Over _ -> g
  Reappointed _ -> retire g
  _ -> g{phase = Over Resigned}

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
      , inForce = withSupport (min asked granted) (unpledged wanted)
      , relations =
          (if wanted.appeal.pledging then promise g.tick else id)
            <$> g.relations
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

-- | A promise is made once. It does not have to be repeated at every meeting.
unpledged :: Action -> Action
unpledged action = action{appeal = appeal{pledging = False}}
  where
    appeal :: Appeal
    appeal = action.appeal

withSupport :: Double -> Action -> Action
withSupport level action =
  action{wishes = wishes{bankSupport = level}}
  where
    wishes :: FiscalInput
    wishes = action.wishes

-- * What outlives the program

{- | Everything that matters for the future of a game, apart from its setup and the
decisions so far (docs/DESIGN.md §8.9). The names of the fields are in the players'
browsers.

The sections are lazy, so that a fallback costs nothing where nothing is missing.
-}
data Memory = Memory
  { economy :: Position
  , cabinet :: Cabinet
  , bubble :: Fever
  , wages :: Movement
  , forum :: Forum
  , noise :: Noise
  , incidents :: Chronicle
  , markets :: Trading
  , habits :: Experience
  , survey :: Desk
  , council :: Gossip
  , session :: Agenda
  }
  deriving (Show, Generic)
  deriving anyclass (Keep)

-- | The latest 'Snapshot', without what follows from the rest.
data Position = Position
  { inputs :: Inputs
  , state :: State Double
  , banksResolved :: Bool
  }
  deriving (Show, Generic)
  deriving anyclass (Keep)

-- | What the statistics office still has to revise.
data Desk = Desk
  { bureau :: Bureau
  , recent :: [Glimpse]
    -- ^ Newest first.
  }
  deriving (Show, Generic)
  deriving anyclass (Keep)

data Gossip = Gossip
  { relations :: Maybe Relations
  , mood :: Wobble
  }
  deriving (Show, Generic)
  deriving anyclass (Keep)

data Agenda = Agenda
  { situation :: Phase
  , settings :: Action
  , awaitingApproval :: Maybe Approval
  , alerted, mistrusted :: Alarm
  , news :: [News]
  , stirs :: [(Double, Stir)]
  }
  deriving (Show, Generic)
  deriving anyclass (Keep)

memorise :: Game -> Memory
memorise g =
  Memory
    { economy =
        Position
          { inputs = g.current.inputs
          , state = g.current.state
          , banksResolved = g.current.banksResolved
          }
    , cabinet = g.nation.cabinet
    , bubble = g.nation.fever
    , wages = g.nation.movement
    , forum = g.nation.forum
    , noise = g.nation.noise
    , incidents = g.nation.chronicle
    , markets = g.nation.trading
    , habits = g.nation.experience
    , survey = Desk{bureau = g.bureau, recent = unrevised}
    , council = Gossip{relations = g.relations, mood = g.mood}
    , session =
        Agenda
          { situation = g.phase
          , settings = g.inForce
          , awaitingApproval = g.awaitingApproval
          , alerted = g.alerted
          , mistrusted = g.mistrusted
          , news = take 60 g.news
          , stirs = g.stirs
          }
    }
  where
    -- The first estimates depend on every instant of the last months. After two years,
    -- the revisions have left nothing of the errors.
    unrevised =
      [ Glimpse
          { tick
          , figures = figuresOf x.truth
          , errors = x.errors
          , approval = x.truth.approval
          }
      | (age, x) <-
          zip [0 .. 2 * stepsPerYear] (NonEmpty.toList g.observations)
      , let tick = g.tick - age
      , age <= quarterly || tick `mod` monthly == 0
      ]

{- | Go on with a game. The observations end with the present one, and the decisions are
those of 'decisions'.
-}
relive
  :: Setup
  -> Calibration
  -> Int
  -- ^ The present tick.
  -> [(Int, Action)]
  -> NonEmpty Observation
  -> [Snapshot]
  -- ^ What happened before the present, newest first, as far as anybody knows.
  -> Memory
  -> Game
relive chosen cal tick past seen earlier memory =
  Game
    { setup = chosen
    , calibration = cal
    , nation =
        Nation
          { clock = tick + 1
          , cabinet = memory.cabinet
          , fever = memory.bubble
          , movement = memory.wages
          , forum = memory.forum
          , noise = memory.noise
          , chronicle = memory.incidents
          , trading = memory.markets
          , experience = memory.habits
          , progress = resumeFrom chosen.scenario.params cal tick current
          }
    , bureau = memory.survey.bureau
    , mood = memory.council.mood
    , tick
    , phase = memory.session.situation
    , inForce = memory.session.settings
    , customary = customaryFor cal
    , awaitingApproval = memory.session.awaitingApproval
    , alerted = memory.session.alerted
    , mistrusted = memory.session.mistrusted
    , current
    , rulers = case chosen.scenario.authority of
        ConsolidatedGovernment -> Nothing
        _ -> Just memory.cabinet.office.party
    , relations = memory.council.relations
    , observations = seen
    , snapshots = current :| earlier
    , news = memory.session.news
    , stirs = memory.session.stirs
    , decisions = past
    }
  where
    current =
      snapshotAt
        chosen.scenario.params
        cal
        tick
        memory.economy.banksResolved
        memory.economy.inputs
        memory.economy.state

customaryFor :: Calibration -> Action
customaryFor cal =
  Action{policy = neutralPolicy, wishes = neutralFiscal cal, appeal = silent}
