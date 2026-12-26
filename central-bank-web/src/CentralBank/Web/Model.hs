{- | The state of the user interface, and how it reacts to the user and the clock.

This is pure. "CentralBank.Web.App" connects it to the browser.
-}
module CentralBank.Web.Model
  ( Model (..)
  , initial
  , Choice (..)
  , Venture (..)
  , Screen (..)
  , Session (..)
  , Pane (..)
  , Speed (..)
  , secondsPerYear
  , Cadence (..)
  , reference
  , Moment (..)
  , moment
  , Message (..)
  , respond
  , nextBeat
  , mayPeek
  , trades
  )
where

import Data.Foldable (find)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe, isNothing)
import Data.Word (Word64)

import CentralBank.Assignments
import CentralBank.Countries hiding (trading)
import CentralBank.Countries qualified as Countries
import CentralBank.Disturbance (ordinary, still, uneventful)
import CentralBank.Economy (Regime (..), stepsPerYear)
import CentralBank.Economy.Params (CalibrationError, Doctrine, leaning)
import CentralBank.Game
import CentralBank.Hindsight (Hindsight, lookBack)
import CentralBank.Random (Seed (..))
import CentralBank.Report (Alarm (..), Report (..))
import CentralBank.Simulation (Action)
import CentralBank.Survey (Precision (..))
import CentralBank.Web.Dial
import CentralBank.Web.Tab

data Model = Model
  { choice :: !Choice
  , screen :: !Screen
  , beat :: !Int
    -- ^ Identifies the latest scheduled tick of the clock. Older ones are void.
  , readsGuide :: !Bool
    -- ^ Time stands still while the player reads the guide.
  , audible :: !Bool
  }
  deriving (Eq)

data Venture
  = -- | Any country under any conditions, all of them known.
    FreePlay
  | -- | A country with hidden traits, under fixed conditions.
    Assigned
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | What the player picks before a game.
data Choice = Choice
  { venture :: !Venture
  , mandate :: !Mandate
  , assignment :: !Assignment
  , country :: !Country
  , fluctuating :: !Bool
  , eventful :: !Bool
    -- ^ Whether incidents escalate and bubbles grow. Only if the economy fluctuates.
  , trading :: !Bool
    -- ^ Whether the country of the sandbox trades with others. Those of the scenarios do.
  , doctrine :: !Doctrine
    -- ^ How far the country of the sandbox follows standard economics. Scenarios hide theirs.
  , regime :: !Regime
  , tenured :: !Tenure
  , surveying :: !Precision
  , seedNumber :: !Word64
  }
  deriving (Show, Eq)

data Screen
  = Choosing !(Maybe CalibrationError)
  | Playing !Session
  deriving (Eq)

data Session = Session
  { game :: !Game
  , draft :: !Action
    -- ^ The decision that the player is preparing in a meeting.
  , speed :: !Speed
  , cadence :: !Cadence
  , heedsIncidents :: !Bool
    -- ^ Hold a meeting whenever something happens.
  , lastDecision :: !(Maybe Report)
    -- ^ What was known when the player last concluded a meeting.
  , pane :: !Pane
    -- ^ What a small screen shows. Large ones show everything.
  , watched :: !Pane
    -- ^ What it returns to when the time runs again.
  , tab :: !Tab
    -- ^ Which charts are on the screen.
  , pointedAt :: !(Maybe Double)
    -- ^ The time that the pointer is showing in the charts.
  , warned :: !(Maybe Game)
    -- ^ The meeting in which the latest wave of unrest was announced.
  , backstage :: !(Maybe Hindsight)
    -- ^ While the player looks behind the scenes, time stands still.
  }
  deriving (Eq)

-- | The parts of the game that do not fit on a small screen together.
data Pane
  = -- | The meeting, or how the time in office ended.
    Deciding
  | -- | The report of the staff.
    Reading
  | -- | The charts and the detailed figures.
    Charting
  deriving (Show, Eq, Ord, Enum, Bounded)

data Speed = Slow | Brisk | Fast
  deriving (Show, Eq, Ord, Enum, Bounded)

{- | Which regular meetings the player attends. The others pass without changes, but
alarms always stop the game.
-}
data Cadence = EveryMeeting | HalfYearly | Yearly | OnlyAlarms
  deriving (Show, Eq, Ord, Enum, Bounded)

secondsPerYear :: Speed -> Double
secondsPerYear = \case
  Slow -> 60
  Brisk -> 15
  Fast -> 4

initial :: Model
initial =
  Model
    { choice =
        Choice
          { venture = FreePlay
          , mandate = CentralBankOnly
          , assignment = IndebtedState
          , country = Ordinary
          , fluctuating = True
          , eventful = True
          , trading = True
          , doctrine = leaning 0
          , regime = Unshakeable
          , tenured = Terms
          , surveying = Surveyed
          , seedNumber = 1
          }
    , screen = Choosing Nothing
    , beat = 0
    , readsGuide = False
    , audible = True
    }

data Message
  = Mounted
  | ChooseVenture !Venture
  | ChooseMandate !Mandate
  | ChooseAssignment !Assignment
  | ChooseCountry !Country
  | ChooseFluctuating !Bool
  | ChooseEventful !Bool
  | ChooseTrading !Bool
  | ChooseDoctrine !Doctrine
  | ChooseRegime !Regime
  | ChooseTenure !Tenure
  | ChoosePrecision !Precision
  | ChooseSeed !Word64
  | -- | Also starts the same game over again.
    Start
  | Leave
  | Turn !Dial !Double
  | -- | Ask the government for a level, or withdraw the request.
    Ask !Dial !(Maybe Double)
  | Conclude
  | CallMeeting
  | -- | Whether to stay for another term.
    Answer !Bool
  | SetSpeed !Speed
  | SetCadence !Cadence
  | HeedIncidents !Bool
  | ReadGuide !Bool
  | SetAudible !Bool
  | -- | Look behind the scenes, or stop doing so.
    Peek !Bool
  | -- | Return to the meeting in which the warning was given.
    Rewind
  | ShowTab !Tab
  | ShowPane !Pane
  | PointAt !(Maybe Double)
  | Beat !Int
  deriving (Show, Eq)

respond :: Message -> Model -> Model
respond message model = case message of
  Mounted -> model
  ChooseMandate mandate ->
    choosing \c ->
      c
        { mandate
        , country =
            if c.country `elem` countriesFor mandate
              then c.country
              else Ordinary
        , assignment =
            if c.assignment `elem` assignmentsFor mandate
              then c.assignment
              else minBound
        }
  ChooseVenture venture -> choosing \c -> c{venture}
  ChooseAssignment assignment -> choosing \c -> c{assignment}
  ChooseCountry country -> choosing \c -> c{country}
  ChooseFluctuating fluctuating -> choosing \c -> c{fluctuating}
  ChooseEventful eventful -> choosing \c -> c{eventful}
  ChooseTrading trading -> choosing \c -> c{trading}
  ChooseDoctrine doctrine -> choosing \c -> c{doctrine}
  ChooseRegime regime -> choosing \c -> c{regime}
  ChooseTenure tenured -> choosing \c -> c{tenured}
  ChoosePrecision surveying -> choosing \c -> c{surveying}
  ChooseSeed seedNumber -> choosing \c -> c{seedNumber}
  Start -> restarted case begin (setupOf model.choice) of
    Left problem -> model{screen = Choosing (Just problem)}
    Right game ->
      model
        { screen =
            Playing
              Session
                { game
                , draft = standing game
                , speed = kept (.speed) Brisk
                , cadence = kept (.cadence) HalfYearly
                , heedsIncidents = kept (.heedsIncidents) True
                , lastDecision = Nothing
                , pane = Deciding
                , watched = kept (.watched) Reading
                , tab =
                    if kept (.tab) Activity `elem` tabsFor (trades model.choice)
                      then kept (.tab) Activity
                      else Activity
                , pointedAt = Nothing
                , warned = Nothing
                , backstage = Nothing
                }
        }
  Leave -> restarted model{screen = Choosing Nothing}
  Turn dial value -> playing \s -> case phase s.game of
    InMeeting _ -> s{draft = turn dial value s.draft}
    _ -> s
  Ask dial wanted -> playing \s -> case phase s.game of
    InMeeting _ -> s{draft = ask dial wanted s.draft}
    _ -> s
  Conclude ->
    restarted $ playing \s ->
      settle
        s
          { game = decide s.draft s.game
          , lastDecision = Just (latestReport s.game)
          }
  CallMeeting -> playing \s -> settle s{game = callMeeting s.game}
  Answer yes ->
    restarted $ playing \s ->
      settle s{game = (if yes then stay else retire) s.game}
  SetSpeed speed -> restarted $ playing \s -> s{speed}
  SetCadence cadence -> playing \s -> s{cadence}
  HeedIncidents heedsIncidents -> playing \s -> s{heedsIncidents}
  ReadGuide readsGuide -> restarted model{readsGuide}
  SetAudible audible -> model{audible}
  Peek yes -> restarted $ playing \s ->
    s
      { backstage =
          if yes && mayPeek model.choice s
            then Just (lookBack s.game)
            else Nothing
      , pointedAt = Nothing
      }
  Rewind -> restarted $ playing \s -> case s.warned of
    Just g -> settle s{game = g, lastDecision = Nothing, pointedAt = Nothing}
    Nothing -> s
  ShowTab tab -> playing \s -> s{tab, pointedAt = Nothing}
  ShowPane pane -> playing \s ->
    s{pane, watched = if pane == Deciding then s.watched else pane}
  PointAt pointedAt -> playing \s -> s{pointedAt}
  Beat n
    | n == model.beat ->
        restarted $ playing \s -> settle s{game = advance s.game}
    | otherwise -> model
  where
    choosing f = case model.screen of
      Choosing _ -> model{choice = f model.choice}
      Playing _ -> model
    playing f = case model.screen of
      Playing s -> model{screen = Playing (facing s (f s))}
      Choosing _ -> model
    restarted m = m{beat = model.beat + 1}
    kept :: (Session -> a) -> a -> a
    kept field preset = case model.screen of
      Playing old -> field old
      Choosing _ -> preset

{- | Whether the player may see hidden values: always in the sandbox, and after the end
of a scenario.
-}
mayPeek :: Choice -> Session -> Bool
mayPeek c s = case (c.venture, phase s.game) of
  (FreePlay, _) -> True
  (Assigned, Over _) -> True
  (Assigned, _) -> False

{- | When the clock should tick next, in seconds, and the message to send then.
'Nothing' while time stands still.
-}
nextBeat :: Model -> Maybe (Double, Message)
nextBeat model = case model.screen of
  Playing s
    | Underway <- phase s.game
    , not model.readsGuide
    , Nothing <- s.backstage ->
        Just
          ( secondsPerYear s.speed / fromIntegral stepsPerYear
          , Beat model.beat
          )
  _ -> Nothing

{- | The report to compare the latest one with: what was known at the last decision,
or, before the first one, what is known about a year ago.
-}
reference :: Session -> Report
reference s =
  fromMaybe
    (fromMaybe (NonEmpty.last reports) (find aYearOld reports))
    s.lastDecision
  where
    reports = history s.game
    aYearOld x = x.time <= (NonEmpty.head reports).time - 1 + 1e-9

{- | What the game is waiting for. The page turns every change into a sound and shows
it in the colours.
-}
data Moment
  = Passing
  | Meeting
  | -- | The player stopped the time.
    Summoned
  | Shaken
  | Alerted
  | -- | The player may stay for another term.
    Asked
  | Honoured
  | Lost
  deriving (Show, Eq, Ord, Enum, Bounded)

moment :: Session -> Moment
moment s = case phase s.game of
  Underway -> Passing
  InMeeting Extraordinary -> Summoned
  InMeeting (Prompted _) -> Shaken
  InMeeting (Gripped _ _) -> Shaken
  InMeeting (Reformed _) -> Shaken
  InMeeting (Alarmed _) -> Alerted
  InMeeting (Mistrusted _) -> Alerted
  InMeeting _ -> Meeting
  Reappointed _ -> Asked
  Over Retired -> Honoured
  Over _ -> Lost

{- | Turn a small screen to the meeting when a decision is due, and back when the time
runs again. The first argument is the session before.
-}
facing :: Session -> Session -> Session
facing old new = case (moment old, moment new) of
  (Passing, Passing) -> new
  (_, Passing) -> new{pane = new.watched}
  (Passing, _) -> new{pane = Deciding}
  _ -> new

-- | Pass a meeting that the player does not want, and prepare the next draft.
settle :: Session -> Session
settle s
  | unwanted =
      s{game = decide (standing s.game) s.game, draft = standing s.game}
  | otherwise = s{draft = standing s.game, warned}
  where
    warned = case phase s.game of
      InMeeting (Alarmed level)
        | level == Warning || isNothing s.warned -> Just s.game
      InMeeting (Mistrusted level)
        | level == Warning || isNothing s.warned -> Just s.game
      _ -> s.warned
    unwanted = case phase s.game of
      InMeeting Regular -> not scheduled
      InMeeting (Prompted _) -> not (s.heedsIncidents || scheduled)
      InMeeting (Gripped _ _) -> not (s.heedsIncidents || scheduled)
      InMeeting (Reformed _) -> not (s.heedsIncidents || scheduled)
      _ -> False
    scheduled =
      onCalendar && case s.cadence of
        EveryMeeting -> True
        HalfYearly -> meetings `mod` 4 == 0
        Yearly -> meetings `mod` 8 == 0
        OnlyAlarms -> False
    ticks =
      round ((latestReport s.game).time * fromIntegral stepsPerYear) :: Int
    (meetings, rest) = ticks `divMod` ticksPerMeeting
    onCalendar = rest == 0

-- | Whether the country trades with others, which the player always knows.
trades :: Choice -> Bool
trades c = case c.venture of
  Assigned -> True
  FreePlay -> c.trading

setupOf :: Choice -> Setup
setupOf c = case c.venture of
  Assigned ->
    Setup
      { scenario = assign c.assignment c.mandate seed
      , seed
      , tenure = Terms
      , precision = Surveyed
      }
  FreePlay ->
    Setup
      { scenario =
          following c.doctrine . (if c.trading then Countries.trading else id) $
            sandbox
              c.country
              c.mandate
              ( case (c.fluctuating, c.eventful) of
                  (False, _) -> still
                  (True, False) -> uneventful ordinary
                  (True, True) -> ordinary
              )
              c.regime
      , seed
      , tenure = c.tenured
      , precision = c.surveying
      }
  where
    seed = Seed c.seedNumber
