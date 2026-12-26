{- | The state of the user interface, and how it reacts to the user and the clock.

This is pure. "CentralBank.Web.App" connects it to the browser.
-}
module CentralBank.Web.Model
  ( Model (..)
  , initial
  , Choice (..)
  , Screen (..)
  , Session (..)
  , Speed (..)
  , secondsPerYear
  , Message (..)
  , respond
  , nextBeat
  )
where

import Data.Word (Word64)

import CentralBank.Countries
import CentralBank.Disturbance (ordinary, still)
import CentralBank.Economy (Regime (..), stepsPerYear)
import CentralBank.Economy.Params (CalibrationError)
import CentralBank.Game
import CentralBank.Random (Seed (..))
import CentralBank.Simulation (Action)
import CentralBank.Web.Dial

data Model = Model
  { choice :: !Choice
  , screen :: !Screen
  , beat :: !Int
    -- ^ Identifies the latest scheduled tick of the clock. Older ones are void.
  }
  deriving (Eq)

-- | What the player picks before a game.
data Choice = Choice
  { mandate :: !Mandate
  , country :: !Country
  , fluctuating :: !Bool
  , regime :: !Regime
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
  , skipsMeetings :: !Bool
    -- ^ Pass regular meetings without any change.
  , pointedAt :: !(Maybe Double)
    -- ^ The time that the pointer is showing in the charts.
  }
  deriving (Eq)

data Speed = Slow | Brisk | Fast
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
          { mandate = CentralBankOnly
          , country = Ordinary
          , fluctuating = True
          , regime = Unshakeable
          , seedNumber = 1
          }
    , screen = Choosing Nothing
    , beat = 0
    }

data Message
  = Mounted
  | ChooseMandate !Mandate
  | ChooseCountry !Country
  | ChooseFluctuating !Bool
  | ChooseRegime !Regime
  | ChooseSeed !Word64
  | -- | Also starts the same game over again.
    Start
  | Leave
  | Turn !Dial !Double
  | Conclude
  | CallMeeting
  | SetSpeed !Speed
  | SkipMeetings !Bool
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
        }
  ChooseCountry country -> choosing \c -> c{country}
  ChooseFluctuating fluctuating -> choosing \c -> c{fluctuating}
  ChooseRegime regime -> choosing \c -> c{regime}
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
                , speed = case model.screen of
                    Playing old -> old.speed
                    Choosing _ -> Slow
                , skipsMeetings = False
                , pointedAt = Nothing
                }
        }
  Leave -> restarted model{screen = Choosing Nothing}
  Turn dial value -> playing \s -> case phase s.game of
    InMeeting _ -> s{draft = turn dial value s.draft}
    _ -> s
  Conclude ->
    restarted $ playing \s -> settle s{game = decide s.draft s.game}
  CallMeeting -> playing \s -> settle s{game = callMeeting s.game}
  SetSpeed speed -> restarted $ playing \s -> s{speed}
  SkipMeetings skipsMeetings ->
    restarted $ playing \s ->
      if skipsMeetings then settle s{skipsMeetings} else s{skipsMeetings}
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
      Playing s -> model{screen = Playing (f s)}
      Choosing _ -> model
    restarted m = m{beat = model.beat + 1}

{- | When the clock should tick next, in seconds, and the message to send then.
'Nothing' while time stands still.
-}
nextBeat :: Model -> Maybe (Double, Message)
nextBeat model = case model.screen of
  Playing s
    | Underway <- phase s.game ->
        Just
          ( secondsPerYear s.speed / fromIntegral stepsPerYear
          , Beat model.beat
          )
  _ -> Nothing

-- | Pass a regular meeting if the player wants that, and prepare the next draft.
settle :: Session -> Session
settle s
  | s.skipsMeetings
  , InMeeting Regular <- phase s.game =
      s{game = decide (standing s.game) s.game, draft = standing s.game}
  | otherwise = s{draft = standing s.game}

setupOf :: Choice -> Setup
setupOf c =
  Setup
    { scenario =
        sandbox
          c.country
          c.mandate
          (if c.fluctuating then ordinary else still)
          c.regime
    , seed = Seed c.seedNumber
    }
