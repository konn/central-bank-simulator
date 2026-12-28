{- | How fast the time runs, and when it stops. The browser remembers this for all games
(docs/DESIGN.md §8.6), apart from the archive.
-}
module CentralBank.Web.Pace
  ( Pace (..)
  , Speed (..)
  , secondsPerYear
  , Cadence (..)
  , usualPace
  , encodePace
  , decodePace
  )
where

import Data.List (find)
import Data.Maybe (fromMaybe)
import Miso.JSON
import Miso.String (MisoString, ms)

data Pace = Pace
  { speed :: !Speed
  , cadence :: !Cadence
  , heedsIncidents :: !Bool
    -- ^ Hold a meeting whenever something happens.
  }
  deriving (Show, Eq)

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

usualPace :: Pace
usualPace = Pace{speed = Brisk, cadence = HalfYearly, heedsIncidents = True}

-- | The names are in the players' browsers: keep the old ones.
encodePace :: Pace -> MisoString
encodePace p =
  encodePure $
    object
      [ "speed" .= ms (show p.speed)
      , "cadence" .= ms (show p.cadence)
      , "heedsIncidents" .= p.heedsIncidents
      ]

-- | Whatever is missing or unknown is as usual.
decodePace :: MisoString -> Pace
decodePace input = case eitherDecode input of
  Right value | Right pace <- parseEither parser value -> pace
  _ -> usualPace
  where
    parser = withObject "a pace" \o -> do
      speed <- known usualPace.speed <$> o .:? "speed"
      cadence <- known usualPace.cadence <$> o .:? "cadence"
      heedsIncidents <- o .:? "heedsIncidents" .!= usualPace.heedsIncidents
      pure Pace{speed, cadence, heedsIncidents}

known :: (Show a, Enum a, Bounded a) => a -> Maybe MisoString -> a
known preset name =
  fromMaybe preset (find ((== name) . Just . ms . show) [minBound .. maxBound])
