-- | What the newspapers put on their front page.
module CentralBank.Web.Press
  ( Lead (..)
  , lead
  , ongoing
  )
where

import Data.List (find)

import CentralBank.Bubble (Craze (..))
import CentralBank.Disturbance (Impact (..), IncidentKind (..), impactOf)
import CentralBank.Game (Ending, News (..))
import CentralBank.Report
import CentralBank.Wages (Stage (..))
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
once fresher news have grown old, and a fad does not displace it.
-}
lead :: Maybe Ending -> Report -> [News] -> Lead
lead (Just why) now _ = Final now.time why
lead Nothing now news =
  case find (\x -> weighty x || crisis x) news of
    Just x -> Newsworthy x
    Nothing -> Pastime (fromIntegral issue / issuesPerYear) issue
  where
    fresh x = now.time - x.time < 1 / 6
    weighty x = fresh x && not (light x && any crisis news)
    crisis = ongoing now news
    light x = case x.event of
      Raving _ Trending -> True
      Rallied Stirring -> True
      Changed _ _ -> True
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
  Raving _ Burst -> strong BubbleBurst
  Happened kind
    | dire kind -> strong kind
  _ -> False
  where
    tight = now.creditSupply < 0.9
    -- Things that happen once are old news long before their effects are gone.
    -- Otherwise hardly any room would be left for light stories.
    strong kind = now.time - x.time < 0.3 * (impactOf kind).fading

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
