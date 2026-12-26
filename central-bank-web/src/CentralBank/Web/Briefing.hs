{- | What the staff of the central bank tells the governor before a decision.

It uses only published statistics, and it judges like a textbook. In some countries
the textbook is wrong; finding that out is part of the game.
-}
module CentralBank.Web.Briefing
  ( Finding (..)
  , Verdict (..)
  , Side (..)
  , findings
  , foreignFindings
  , Advice (..)
  , advise
  , shortOfReserves
  , Strain (..)
  , reserveStrain
  , heldBack
  , stirring
  , Record (..)
  , recordSince
  , since
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty

import CentralBank.Economy (stepsPerYear)
import CentralBank.Economy.Dynamics (cripplingShortage)
import CentralBank.Report (Alarm (..), Report (..), scarceReserves)
import CentralBank.Survey (monthly)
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
  [ judge x Inflation 2 (2.5, 1) (1, 2.5)
  , judge x Unemployment 5 (5, 1.5) (1.5, 4)
  , judge x CapitalAdequacy 10 (3, 1) (never, never)
  , judge x FirmDebt 80 (never, never) (30, 65)
  ]

-- | The currency and the means to defend it, for countries that trade.
foreignFindings :: Report -> [Finding]
foreignFindings x =
  [ judge x ExchangeRate 100 (30, 15) (15, 35)
  , judge x ForeignReserves 15 (100 * (0.15 - scarceReserves), 8) (never, never)
  ]

never :: Double
never = 1 / 0

-- | The usual level, then what is too low (alarming, notable) and what is too high
-- (notable, alarming), as distances from it.
judge
  :: Report
  -> Statistic
  -> Double
  -> (Double, Double)
  -> (Double, Double)
  -> Finding
judge x statistic normal (farBelow, below) (above, farAbove) =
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

-- | How a period went, in per cent.
data Record = Record
  { averageInflation, averageUnemployment :: !Double
  , before, after :: !Report
  , tenseYears :: !Double
    -- ^ How long social unrest was visible.
  }
  deriving (Show, Eq)

-- | The reports from the given time on. Newest first, and never empty.
since :: Double -> NonEmpty Report -> NonEmpty Report
since start (latest :| earlier) =
  latest :| takeWhile ((>= start - 1e-9) . (.time)) earlier

-- | The record from the given time until the latest report. Reports are newest first.
recordSince :: Double -> NonEmpty Report -> Record
recordSince start reports =
  Record
    { averageInflation = mean Inflation
    , averageUnemployment = mean Unemployment
    , before = NonEmpty.last period
    , after = NonEmpty.head reports
    , tenseYears =
        fromIntegral (length (NonEmpty.filter ((> Quiet) . (.alarm)) period))
          / fromIntegral stepsPerYear
    }
  where
    period = since start reports
    mean statistic =
      sum (fmap (measure statistic) period) / fromIntegral (length period)

-- | Whether banks need the central bank to meet their payments.
shortOfReserves :: Report -> Bool
shortOfReserves x = x.emergencyLoans > 1e-3

-- | How much a shortage of reserves matters.
data Strain
  = -- | It hardly affects lending yet.
    Slight
  | -- | The central bank already lends readily enough to keep credit flowing.
    Supported
  | -- | Banks hold back loans because of it.
    Severe
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | The first argument is how readily the central bank lends in an emergency, from 0 to 1.
reserveStrain :: Double -> Report -> Maybe Strain
reserveStrain lending x
  | not (shortOfReserves x) = Nothing
  | heldBack lending x >= 0.1 = Just Severe
  | lending >= 0.5 = Just Supported
  | otherwise = Just Slight

{- | The share of loans that banks withhold for want of reserves, whatever their capital.
The first argument is the same as for 'reserveStrain'.
-}
heldBack :: Double -> Report -> Double
heldBack lending x =
  (1 - lending) * min 1 (x.emergencyLoans / cripplingShortage)

{- | What has eroded stability within the past month, and the change of stability in
points. Reports are newest first.
-}
stirring :: NonEmpty Report -> ([Statistic], Double)
stirring (now :| earlier) =
  ( filter
      ((> 0.01) . growth)
      [UnrestOverBanks, UnrestOverPrices, UnrestOverJobs]
  , growth Stability
  )
  where
    before = NonEmpty.last (now :| take monthly earlier)
    growth statistic = measure statistic now - measure statistic before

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
