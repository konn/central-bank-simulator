{- | How the charts and the detailed figures are divided, so that they need no scrolling.

What the player needs for every decision is not here: it stays on the screen.
-}
module CentralBank.Web.Tab
  ( Tab (..)
  , tabsFor
  , concern
  , concernAbout
  )
where

import CentralBank.Report (Alarm (..), Report (..))
import CentralBank.Web.Briefing
import CentralBank.Web.Statistic

data Tab
  = Activity
  | Money
  | Assets
  | Abroad
  | People
  | Details
  | Everything
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | The argument is whether the country trades.
tabsFor :: Bool -> [Tab]
tabsFor trades = filter (\tab -> trades || tab /= Abroad) [minBound ..]

{- | How serious the worst thing is that a tab shows, so that nothing goes wrong unseen.
The first argument is how readily the central bank lends in an emergency, from 0 to 1.
-}
concern :: Double -> Report -> Tab -> Verdict
concern lending x = \case
  Activity -> worst [Inflation, Unemployment]
  Money -> worst [DebtCredit, FirmDebt, CapitalAdequacy]
  Assets -> worst [SharePrices, LandPrices]
  Abroad -> worst [ExchangeRate, ForeignReserves]
  People -> worst [Stability]
  Details -> max credit $ case reserveStrain lending x of
    Just Severe -> Alarming
    Just Slight -> Notable
    _ -> Normal
  Everything -> Normal
  where
    worst = maximum . map (concernAbout x)
    credit
      | x.creditSupply < 0.5 = Alarming
      | x.creditSupply < 0.99 = Notable
      | otherwise = Normal

-- | How serious the state of a single figure is. The marks of the tabs follow from it.
concernAbout :: Report -> Statistic -> Verdict
concernAbout x = \case
  DebtCredit -> alarming x.debtAlarm
  Stability -> alarming x.alarm
  statistic ->
    maximum
      ( Normal
          : [ f.verdict
            | f <- findings x <> foreignFindings x <> marketFindings x
            , f.statistic == statistic
            ]
      )
  where
    alarming = \case
      Quiet -> Normal
      Warning -> Notable
      Emergency -> Alarming
