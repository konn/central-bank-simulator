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
  , Review (..)
  , Pane (..)
  , Pace (..)
  , Speed (..)
  , secondsPerYear
  , Cadence (..)
  , usualPace
  , encodePace
  , decodePace
  , reference
  , Moment (..)
  , moment
  , Message (..)
  , respond
  , nextBeat
  , mayPeek
  , freshDemand
  , bargainOffered
  , trades

    -- * Keeping games
  , Filing (..)
  , filing
  )
where

import Data.Foldable (find)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe)
import Data.Word (Word64)
import Miso.String (MisoString)
import Miso.String qualified as MS

import CentralBank.Assignments
import CentralBank.Council (Demand (..), Relations (..))
import CentralBank.Countries hiding (learning, trading)
import CentralBank.Economy (Regime (..), stepsPerYear)
import CentralBank.Economy.Params (CalibrationError, Doctrine, leaning)
import CentralBank.Fiscal (Appeal (..))
import CentralBank.Game
import CentralBank.Hindsight (Hindsight, lookBack)
import CentralBank.Report (Alarm (..), Report (..))
import CentralBank.Revival (Revival (..))
import CentralBank.Simulation (Action (..))
import CentralBank.Survey (Precision (..))
import CentralBank.Web.Archive
import CentralBank.Web.Choice
import CentralBank.Web.Dial
import CentralBank.Web.Pace
import CentralBank.Web.Tab
import CentralBank.Web.Theme (Theme (..))

data Model = Model
  { choice :: !Choice
  , screen :: !Screen
  , archive :: ![Entry]
    -- ^ Earlier games, newest first.
  , beat :: !Int
    -- ^ Identifies the latest scheduled tick of the clock. Older ones are void.
  , readsGuide :: !Bool
    -- ^ Time stands still while the player reads the guide.
  , nextLabel :: !MisoString
    -- ^ The name for the next game, or nothing.
  , delivery :: !(Maybe Delivery)
    -- ^ What became of the file or the text that the player has just given.
  , audible :: !Bool
  , theme :: !Theme
  , pace :: !Pace
  }
  deriving (Eq)

data Screen
  = Choosing !(Maybe CalibrationError)
  | Playing !Session
  | -- | An earlier game, as it is in the archive.
    Reviewing !Review
  deriving (Eq)

data Review = Review
  { entry :: !Entry
  , details :: !Details
  , leaf :: !Tab
    -- ^ Which charts are on the screen.
  , inspected :: !(Maybe Double)
    -- ^ The time that the pointer is showing in them.
  , lost :: !Bool
    -- ^ This version could not bring the game back.
  , copied :: !(Maybe Bool)
    -- ^ Whether the player's attempt to copy it to the clipboard went well.
  , doomed :: !Bool
    -- ^ The player is asked whether to erase it.
  }
  deriving (Eq)

data Session = Session
  { game :: !Game
  , file :: !(Maybe MisoString)
    -- ^ Where the game is kept in the archive.
  , label :: !MisoString
    -- ^ The name that the player gave to it, or nothing.
  , draft :: !Action
    -- ^ The decision that the player is preparing in a meeting.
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
  , doubting :: !Bool
    -- ^ While the player thinks about resigning, time stands still.
  , writing :: !Bool
    -- ^ While the player writes the name, time stands still, so that no meeting takes the
    -- field away.
  , backstage :: !(Maybe Hindsight)
    -- ^ While the player looks behind the scenes, time stands still.
  , rebuilt :: !Bool
    -- ^ The state of the country is only a guess from the statistics of an older version.
    -- The player learns about it in the first meeting.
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

initial :: Model
initial =
  Model
    { choice = usual
    , screen = Choosing Nothing
    , archive = []
    , beat = 0
    , readsGuide = False
    , nextLabel = ""
    , delivery = Nothing
    , audible = True
    , theme = Automatic
    , pace = usualPace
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
  | ChoosePressing !Bool
  | ChooseLearning !Bool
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
  | -- | Whether to promise the government what it demands, in return for its help.
    Pledge !Bool
  | -- | Think about resigning, or stop doing so.
    Doubt !Bool
  | Resign
  | SetSpeed !Speed
  | SetCadence !Cadence
  | HeedIncidents !Bool
  | -- | What the browser remembers of the three above.
    Paced !Pace
  | ReadGuide !Bool
  | SetAudible !Bool
  | SetTheme !Theme
  | -- | Look behind the scenes, or stop doing so.
    Peek !Bool
  | -- | Return to the meeting in which the warning was given.
    Rewind
  | ShowTab !Tab
  | ShowPane !Pane
  | PointAt !(Maybe Double)
  | -- | What the archive holds, and the game to go on with, when the page has been opened.
    Recalled ![Entry] !(Maybe (Entry, Details))
  | Listed ![Entry]
  | -- | Write all games of the archive into a file.
    Export
  | -- | Whether the game under review is on the clipboard now.
    Copied !Bool
  | -- | The player has chosen a file or pasted a text, and the browser has read it.
    Delivered
  | -- | The archive after taking the games in it.
    Unpacked !Delivery ![Entry]
  | -- | Where the new game will be kept.
    Filed !MisoString
  | -- | Fetch a game from the archive, by its key.
    Open !MisoString
  | Opened !Entry !Details
  | -- | Go on with the game under review, or see its end again.
    Resume
  | -- | Name the game on the screen, or the next one.
    Rename !MisoString
  | -- | Whether the player is in the field for the name.
    Write !Bool
  | -- | Whether to erase the game under review, before doing it.
    Doom !Bool
  | Erase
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
  ChoosePressing pressing -> choosing \c -> c{pressing}
  ChooseLearning learning -> choosing \c -> c{learning}
  ChooseDoctrine doctrine -> choosing \c -> c{doctrine}
  ChooseRegime regime -> choosing \c -> c{regime}
  ChooseTenure tenured -> choosing \c -> c{tenured}
  ChoosePrecision surveying -> choosing \c -> c{surveying}
  ChooseSeed seedNumber -> choosing \c -> c{seedNumber}
  Start -> restarted case begin (setupOf chosen) of
    Left problem -> model{choice = chosen, screen = Choosing (Just problem)}
    Right game ->
      model
        { choice = chosen
        , nextLabel = ""
        , screen = Playing (opening chosen game){label = named}
        }
  Leave -> restarted (inviting model)
  Turn dial value -> playing \s -> case phase s.game of
    InMeeting _ -> s{draft = turn dial value s.draft}
    _ -> s
  Ask dial wanted -> playing \s -> case phase s.game of
    InMeeting _ -> s{draft = ask dial wanted s.draft}
    _ -> s
  Conclude ->
    restarted $ playing \s ->
      settled
        s
          { game =
              decide
                (if bargainOffered s then s.draft else pledge False s.draft)
                s.game
          , lastDecision = Just (latestReport s.game)
          , rebuilt = False
          , writing = False
          }
  CallMeeting -> playing \s -> settled s{game = callMeeting s.game}
  Answer yes ->
    restarted $ playing \s ->
      settled s{game = (if yes then stay else retire) s.game}
  Pledge yes -> playing \s -> case phase s.game of
    InMeeting _ -> s{draft = pledge yes s.draft}
    _ -> s
  Doubt doubting -> restarted $ playing \s -> s{doubting}
  Resign ->
    restarted $ playing \s -> settled s{game = resign s.game, doubting = False}
  SetSpeed speed -> restarted model{pace = model.pace{speed}}
  SetCadence cadence -> model{pace = model.pace{cadence}}
  HeedIncidents heedsIncidents ->
    model{pace = model.pace{heedsIncidents}}
  Paced pace -> restarted model{pace}
  ReadGuide readsGuide -> restarted model{readsGuide}
  SetAudible audible -> model{audible}
  SetTheme theme -> model{theme}
  Peek yes -> restarted $ playing \s ->
    s
      { backstage =
          if yes && mayPeek model.choice s
            then Just (lookBack s.game)
            else Nothing
      , pointedAt = Nothing
      }
  Rewind -> restarted $ playing \s -> case s.warned of
    Just g -> settled s{game = g, lastDecision = Nothing, pointedAt = Nothing}
    Nothing -> s
  ShowTab tab -> case model.screen of
    Reviewing r ->
      model{screen = Reviewing r{leaf = tab, inspected = Nothing}}
    _ -> playing \s -> s{tab, pointedAt = Nothing}
  ShowPane pane -> playing \s ->
    s{pane, watched = if pane == Deciding then s.watched else pane}
  PointAt pointedAt -> case model.screen of
    Reviewing r -> model{screen = Reviewing r{inspected = pointedAt}}
    _ -> playing \s -> s{pointedAt}
  Recalled archive unfinished ->
    fromMaybe model{archive} do
      (entry, details) <- unfinished
      resumed entry details model{archive}
  Listed archive -> model{archive}
  Export -> model
  Copied copied -> reviewing \r -> r{copied = Just copied}
  Delivered -> model
  Unpacked delivery archive -> model{archive, delivery = Just delivery}
  Filed key -> playing \s -> s{file = Just key}
  Open _ -> model
  Opened entry details -> case model.screen of
    Choosing _ ->
      model
        { delivery = Nothing
        , screen =
            Reviewing
              Review
                { entry
                , details
                , leaf = Activity
                , inspected = Nothing
                , lost = False
                , copied = Nothing
                , doomed = False
                }
        }
    _ -> model
  Resume -> case model.screen of
    Reviewing r ->
      fromMaybe
        model{screen = Reviewing r{lost = True}}
        (resumed r.entry r.details model)
    _ -> model
  Rename wanted -> case model.screen of
    Reviewing Review{entry = Entry{key, updated, summary}, ..} ->
      model
        { screen =
            Reviewing
              Review
                { entry =
                    Entry{key, updated, summary = summary{title = label}}
                , ..
                }
        }
    Choosing _ -> model{nextLabel = label}
    Playing _ -> playing \s -> s{label}
    where
      label = MS.take 40 wanted
  Write writing -> restarted $ playing \s -> s{writing}
  Doom doomed -> reviewing \r -> r{doomed}
  Erase -> case model.screen of
    Reviewing r ->
      (inviting model)
        { archive = filter ((/= r.entry.key) . (.key)) model.archive
        }
    _ -> model
  Beat n
    | n == model.beat ->
        restarted $ playing \s -> settled s{game = advance s.game}
    | otherwise -> model
  where
    settled = settle model.pace
    choosing f = case model.screen of
      Choosing _ -> model{choice = f model.choice}
      _ -> model
    playing f = case model.screen of
      Playing s -> model{screen = Playing (facing s (f s))}
      _ -> model
    reviewing f = case model.screen of
      Reviewing r -> model{screen = Reviewing (f r)}
      _ -> model
    -- A game under review can be played again from its beginning.
    chosen = case model.screen of
      Reviewing r -> r.entry.summary.conditions
      Choosing _
        -- Only older games go on without demands, and with countries that never change.
        | Assigned <- model.choice.venture ->
            offered{pressing = True, learning = True}
        | otherwise -> offered
      _ -> model.choice
    named = case model.screen of
      Choosing _ -> model.nextLabel
      _ -> ""
    -- The player cannot choose these, but may come from an older game.
    offered =
      model.choice
        { honeymoon = True
        , debatable = True
        , gossiping = True
        , organised = True
        }
    -- The next game may have the conditions of the last one, but not its former preset.
    inviting m = m{screen = Choosing Nothing, choice = updated}
      where
        updated
          | m.choice.mainstream || m.choice.doctrine /= leaning 0 =
              m.choice{mainstream = True}
          | otherwise = m.choice{mainstream = True, doctrine = usual.doctrine}
    restarted m = m{beat = model.beat + 1}
    opening choice game =
      Session
        { game
        , file = Nothing
        , label = ""
        , draft = standing game
        , lastDecision = Nothing
        , pane = Deciding
        , watched = kept (.watched) Reading
        , tab =
            if kept (.tab) Activity `elem` tabsFor (trades choice)
              then kept (.tab) Activity
              else Activity
        , pointedAt = Nothing
        , warned = Nothing
        , doubting = False
        , writing = False
        , backstage = Nothing
        , rebuilt = False
        }
    -- Time stands still at first, because the player may have forgotten everything.
    resumed entry details m = do
      let choice = entry.summary.conditions
      (revival, reopened) <- reopen choice details
      let game = callMeeting reopened
      pure . restarted $
        m
          { choice
          , screen =
              Playing
                (opening choice game)
                  { file = Just entry.key
                  , label = entry.summary.title
                  , rebuilt = revival == Estimated
                  , lastDecision = do
                      (t, _) <- listToMaybe (decisions game)
                      find ((<= t) . ticksOf) (history game)
                  }
          }
    ticksOf x = round (x.time * fromIntegral stepsPerYear) :: Int
    kept :: (Session -> a) -> a -> a
    kept field preset = case model.screen of
      Playing old -> field old
      _ -> preset

{- | Whether the player may see hidden values: always in the sandbox, and after the end
of a scenario.
-}
mayPeek :: Choice -> Session -> Bool
mayPeek c s = case (c.venture, phase s.game) of
  (FreePlay, _) -> True
  (Assigned, Over _) -> True
  (Assigned, _) -> False

-- | What the government demands in this very meeting.
freshDemand :: Game -> Maybe Demand
freshDemand g = do
  demand <- relations g >>= (.demand)
  if demand.since == elapsed g then Just demand else Nothing

{- | Whether the government offers its help in return for a promise: if the player asks for
more than it does, or if the banks are in trouble. It does not trust a liar again.
-}
bargainOffered :: Session -> Bool
bargainOffered s =
  isJust (freshDemand s.game)
    && maybe False (not . (.spurned)) (relations s.game)
    && (now.capitalAdequacy < 0.07 || any apart requestedLevels)
  where
    now = latestReport s.game
    appeal = s.draft.appeal
    apart (wanted, level) = abs (wanted - level) >= 0.01 - 1e-9
    requestedLevels =
      [(x, now.spendingShare) | Just x <- [appeal.askedSpending]]
        <> [(x, now.taxRate) | Just x <- [appeal.askedTaxes]]

-- | Promise to do what the government demands, or do not.
pledge :: Bool -> Action -> Action
pledge pledging Action{policy, wishes, appeal} =
  Action{policy, wishes, appeal = appeal{pledging}}

{- | When the clock should tick next, in seconds, and the message to send then.
'Nothing' while time stands still.
-}
nextBeat :: Model -> Maybe (Double, Message)
nextBeat model = case model.screen of
  Playing s
    | Underway <- phase s.game
    , not model.readsGuide
    , not s.doubting
    , not s.writing
    , Nothing <- s.backstage ->
        Just
          ( secondsPerYear model.pace.speed / fromIntegral stepsPerYear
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
  InMeeting (Pressed _) -> Shaken
  InMeeting (Reformed _) -> Shaken
  InMeeting (Alarmed _) -> Alerted
  InMeeting (Mistrusted _) -> Alerted
  InMeeting _ -> Meeting
  Reappointed _ -> Asked
  Over Retired -> Honoured
  Over Resigned -> Honoured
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

-- | What to write into the archive.
data Filing = Filing
  { key :: !MisoString
  , summary :: !Summary
  , details :: !(Maybe Details)
    -- ^ 'Nothing' if only the summary has changed.
  , unfinished :: !Bool
    -- ^ Whether to go on with this game when the page is opened again.
  }
  deriving (Show, Eq)

{- | What has to be kept after a message, given the model that it led to. Games without any
decision are not worth it. While the time runs, a few months may get lost.
-}
filing :: Message -> Model -> Maybe Filing
filing message model = case model.screen of
  Playing s
    | Just key <- s.file
    , not (null (decisions s.game))
    , Just complete <- extent s ->
        let summary = summarise s.label model.choice s.game
         in Just
              Filing
                { key
                , summary
                , details =
                    if complete
                      then Just (detailsOf model.choice s.game)
                      else Nothing
                , unfinished = isNothing summary.ending
                }
  Reviewing Review{entry = Entry{key, summary}}
    | Rename _ <- message ->
        Just
          Filing
            { key
            , summary
            , details = Nothing
            , unfinished = isNothing summary.ending
            }
  _ -> Nothing
  where
    extent s = case message of
      Rename _ -> Just False
      Beat _
        | moment s /= Passing || elapsed s.game `mod` 12 == 0 -> Just True
      Filed _ -> Just True
      Conclude -> Just True
      CallMeeting -> Just True
      Answer _ -> Just True
      Resign -> Just True
      Rewind -> Just True
      Leave -> Just True
      _ -> Nothing

-- | Pass a meeting that the player does not want, and prepare the next draft.
settle :: Pace -> Session -> Session
settle pace s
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
    unwanted =
      isNothing (freshDemand s.game) && case phase s.game of
        InMeeting Regular -> not scheduled
        InMeeting (Prompted _) -> not (pace.heedsIncidents || scheduled)
        InMeeting (Gripped _ _) -> not (pace.heedsIncidents || scheduled)
        InMeeting (Pressed _) -> not (pace.heedsIncidents || scheduled)
        InMeeting (Reformed _) -> not (pace.heedsIncidents || scheduled)
        _ -> False
    scheduled =
      onCalendar && case pace.cadence of
        EveryMeeting -> True
        HalfYearly -> meetings `mod` 4 == 0
        Yearly -> meetings `mod` 8 == 0
        OnlyAlarms -> False
    ticks =
      round ((latestReport s.game).time * fromIntegral stepsPerYear) :: Int
    (meetings, rest) = ticks `divMod` ticksPerMeeting
    onCalendar = rest == 0
