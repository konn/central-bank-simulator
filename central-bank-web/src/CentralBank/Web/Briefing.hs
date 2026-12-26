{- | What the staff of the central bank tells the governor before a decision.

It uses only published statistics, and it judges like a textbook. In some countries
the textbook is wrong; finding that out is part of the game.
-}
module CentralBank.Web.Briefing
  ( Finding (..)
  , Verdict (..)
  , Side (..)
  , findings
  , Advice (..)
  , advise
  )
where

import CentralBank.Report (Report)
import CentralBank.Web.Statistic

data Finding = Finding
  { statistic :: !Statistic
  , verdict :: !Verdict
  , side :: !Side
  }
  deriving (Show, Eq)

data Verdict = Normal | Notable | Alarming
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | On which side of its normal level a statistic is.
data Side = Below | Above
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | Prices, jobs, banks, and the debts of firms.
findings :: Report -> [Finding]
findings x =
  [ judge Inflation 2 (2.5, 1) (1, 2.5)
  , judge Unemployment 5 (5, 1.5) (1.5, 4)
  , judge CapitalAdequacy 10 (3, 1) (never, never)
  , judge FirmDebt 80 (never, never) (30, 65)
  ]
  where
    never = 1 / 0
    -- Below: (alarming, notable); above: (notable, alarming).
    judge statistic normal (farBelow, below) (above, farAbove) =
      Finding
        { statistic
        , side = if gap < 0 then Below else Above
        , verdict
        }
      where
        gap = measure statistic x - normal
        verdict
          | gap <= -farBelow || gap >= farAbove = Alarming
          | gap <= -below || gap >= above = Notable
          | otherwise = Normal

data Advice
  = Tighten
  | -- | Tighten, but with care for debtors or banks.
    TightenGently
  | Ease
  | -- | Ease although the policy rate cannot fall any further.
    EaseWithBonds
  | Wait
  | -- | Prices call for higher rates, and jobs for lower ones.
    Torn
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | The second argument is the policy rate in force, in per cent.
advise :: Report -> Double -> Advice
advise x rate
  | heat >= 1 && slack >= 1.5 = Torn
  | pressure > 0.75 = if fragile then TightenGently else Tighten
  | pressure < -0.75 = if rate <= 0.25 then EaseWithBonds else Ease
  | otherwise = Wait
  where
    heat = measure Inflation x - 2
    slack = measure Unemployment x - 5
    pressure = heat - 0.5 * slack
    fragile =
      or
        [ f.verdict /= Normal
        | f <- findings x
        , f.statistic `elem` [CapitalAdequacy, FirmDebt]
        ]
