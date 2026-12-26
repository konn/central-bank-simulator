-- | What the newspapers put on their front page.
module CentralBank.Web.Press
  ( Lead (..)
  , lead
  , ongoing
  )
where

import Control.Applicative ((<|>))
import Data.List (find)

import CentralBank.Bubble (Craze (..))
import CentralBank.Disturbance (Impact (..), IncidentKind (..), impactOf)
import CentralBank.Game (Ending, News (..))
import CentralBank.Report
import CentralBank.Web.Briefing (shortOfReserves)

data Lead
  = -- | How the player's time in office ended, and when.
    Final !Double !Ending
  | -- | Something fresh, or a crisis that is not over.
    Newsworthy !News
  | -- | Nothing serious is going on. Carries the date of the issue and its number.
    Pastime !Double !Int
  deriving (Show, Eq)

{- | The front page, given how the game ended if it did, the latest report, and the news,
newest first. Nothing displaces the end of a governor. A crisis returns to the front page
once fresher news have grown old, and a fad does not displace it. Without a crisis, a
bubble stays there while it grows.
-}
lead :: Maybe Ending -> Report -> [News] -> Lead
lead (Just why) now _ = Final now.time why
lead Nothing now news =
  case find (\x -> weighty x || crisis x) news <|> find (growing news) news of
    Just x -> Newsworthy x
    Nothing -> Pastime (fromIntegral issue / issuesPerYear) issue
  where
    fresh x = now.time - x.time < 0.25
    weighty x = fresh x && not (light x && any crisis news)
    crisis = ongoing now news
    light x = case x.event of
      Raving _ Trending -> True
      _ -> False
    issue = floor (now.time * issuesPerYear + 1e-6)
    issuesPerYear = 6

-- | Whether something is a crisis that is still going on.
ongoing :: Report -> [News] -> News -> Bool
ongoing now news x = case x.event of
  AlarmRaised level -> now.alarm >= level
  DebtDoubted level -> now.debtAlarm >= level
  BanksFailed -> tight
  BailoutBegan -> now.publicStake > 1e-3 && tight
  ReservesRanShort -> shortOfReserves now
  ForeignReservesRanLow ->
    now.foreignReserves < scarceReserves && now.exchangeRate > 1.1
  ShortageBegan ->
    null [() | y <- news, y.event == ShortageEnded, y.time > x.time]
  Raving _ Burst -> now.time - x.time < (impactOf BubbleBurst).fading
  Happened kind
    | dire kind -> now.time - x.time < (impactOf kind).fading
  _ -> False
  where
    tight = now.creditSupply < 0.9

-- | Whether it is about a bubble that has not burst. The first argument is all the news.
growing :: [News] -> News -> Bool
growing news x = case x.event of
  Raving _ Trending -> False
  Raving fad craze ->
    craze /= Burst && null [() | y <- news, y.event == Raving fad Burst]
  _ -> False

dire :: IncidentKind -> Bool
dire = \case
  CostlyResources -> True
  PoorHarvest -> True
  MarketCrash -> True
  Epidemic -> True
  Disaster -> True
  BankRumour -> True
  BubbleBurst -> True
  Mania -> False
  CapitalFlight -> True
  ForeignRecession -> True
  ForeignTightening -> True
  CheapResources -> False
  RichHarvest -> False
  MarketRally -> False
  Invention -> False
  Scandal -> False
  Festivity -> False
  CapitalInflow -> False
  ForeignBoom -> False
