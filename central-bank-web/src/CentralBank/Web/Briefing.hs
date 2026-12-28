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
  , marketFindings
  , marketSwings
  , heavyDebts
  , Advice (..)
  , advise
  , guideRates
  , textbookRates
  , attainableBand
  , Lean (..)
  , lean
  , attainable
  , Counsel (..)
  , Suspicion (..)
  , counsel
  , noticedLately
  , shortOfReserves
  , Strain (..)
  , reserveStrain
  , heldBack
  , marginsSqueezed
  , soundBanks
  , stirring
  , Record (..)
  , recordSince
  , since
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty

import CentralBank.Council
  ( Band (..)
  , Claim (..)
  , Demand (..)
  , School (..)
  , bookBand
  , bookRateOf
  , excess
  , foreseen
  , obeying
  )
import CentralBank.Economy (stepsPerYear)
import CentralBank.Economy.Dynamics (Habit, PolicyInput (..), cripplingShortage)
import CentralBank.Game (News (..))
import CentralBank.Report (Alarm (..), Event (..), Report (..), scarceReserves)
import CentralBank.Simulation (Action)
import CentralBank.Survey (monthly)
import CentralBank.Web.Dial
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

-- | How obedient the governor would look by meeting a demand.
data Suspicion
  = Harmless
  | -- | Economists can defend it, but people will argue about the motives.
    Divisive
  | Doubtful
  | Servile
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | What the staff thinks of a demand about the policy rate or the bonds.
data Counsel = Counsel
  { guide :: !Band
    -- ^ The 'textbookRates'.
  , resulting :: !Double
    -- ^ The policy rate if the demand is met.
  , suspicion :: !Suspicion
  , curable :: !Bool
    -- ^ Whether bonds could be traded as demanded without harm, if the policy rate
    -- moved to the guide.
  }
  deriving (Show, Eq)

-- | Given the 'textbookRates', and the 'bookRate' if people argue about motives. Nobody minds what the central bank does about demands that
-- concern the banks.
counsel :: Band -> Maybe Double -> Demand -> PolicyInput -> Maybe Counsel
counsel guide talked d planned
  | d.claim `elem` [LooserBanks, StricterBanks, LeanerReserves] = Nothing
  | otherwise =
      Just
        Counsel
          { guide
          , resulting = met.policyRate
          , suspicion
          , curable =
              d.claim `elem` [MoreBonds, FewerBonds]
                && suspicion >= Doubtful
                && guide.upper >= range.lowest / 100 - unnoticed
                && guide.lower <= range.highest / 100 + unnoticed
          }
  where
    met = obeying d planned
    range = rangeOf PolicyRate
    gap = excess d.claim guide met
    unnoticed = 0.0025
    suspicion
      | gap <= unnoticed =
          if maybe
            False
            (>= 0.4)
            (talked >>= \book -> foreseen guide book d met)
            then Divisive
            else Harmless
      | gap < 0.01 = Doubtful
      | otherwise = Servile

{- | How the country has changed according to the news of the last two years, given newest
first. Only the latest about each habit counts.
-}
noticedLately :: Report -> [News] -> [(Habit, Bool)]
noticedLately now news =
  [ found
  | habit <- [minBound .. maxBound]
  , found : _ <- [[(h, up) | (h, up) <- recent, h == habit]]
  ]
  where
    recent =
      [ (habit, up)
      | x <- takeWhile ((>= now.time - 2) . (.time)) news
      , Changed habit up <- [x.event]
      ]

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

-- | Prices that only make sense if somebody else pays even more.
marketFindings :: Report -> [Finding]
marketFindings x =
  [ judge x SharePrices 100 (never, 45) (50, 100)
  , judge x LandPrices 100 (never, 25) (30, 70)
  ]

{- | Shares and land that are strangely dear, and those that are strangely cheap. The
reasons differ, but those of each group belong together.
-}
marketSwings :: Report -> [(Side, NonEmpty Finding)]
marketSwings x =
  [ (side, found)
  | side <- [Above, Below]
  , Just found <-
      [ NonEmpty.nonEmpty
          [f | f <- marketFindings x, f.verdict /= Normal, f.side == side]
      ]
  ]

-- | Whether firms owe more than usual, so that a fall of prices could reach the banks.
heavyDebts :: Report -> Bool
heavyDebts x =
  or [f.verdict /= Normal | f <- findings x, f.statistic == FirmDebt]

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

-- | Whether the capital of banks is close to its usual level.
soundBanks :: Report -> Bool
soundBanks x =
  and [f.verdict == Normal | f <- findings x, f.statistic == CapitalAdequacy]

{- | Whether negative rates have begun to wear the banks out: they cannot pass them on to
depositors. Going back to zero at this point still keeps credit flowing (docs/DESIGN.md
§6.12).
-}
marginsSqueezed :: Report -> Bool
marginsSqueezed x = x.policyRate < -1e-9 && not (soundBanks x)

data Advice
  = Tighten
  | -- | Tighten, but with care for debtors or banks.
    TightenGently
  | Ease
  | -- | Ease although hardly any ordinary rate cut is left. These other means are, the
    -- strongest first.
    EaseOtherwise ![Dial]
  | Wait
  | -- | The policy rate has already reached what the guide asks for.
    Enough
  | -- | It has gone far beyond that.
    Overdone
  | -- | The policy rate is far from the guide, but nothing is wrong.
    Apart
  | -- | Prices call for higher rates, and jobs for lower ones.
    Torn
  | -- | The same, but no school would recommend the present rate.
    Outside
  deriving (Show, Eq, Ord)

-- | The policy rates that textbooks recommend for the published inflation and
-- unemployment, as far as the player can set them. They know nothing about debts, banks
-- and the currency. The first argument tells whether economists differ.
guideRates :: Bool -> Report -> Band
guideRates debatable = attainableBand . textbookRates debatable

-- | The same, even if no central bank could set them. People judge by these.
textbookRates :: Bool -> Report -> Band
textbookRates debatable x = bookBand debatable x.inflation x.unemployment

-- | The nearest rates that the player can set.
attainableBand :: Band -> Band
attainableBand x = Band{lower = attainable x.lower, upper = attainable x.upper}

-- | Which end of the band somebody prefers who cares most about prices.
data Lean
  = PricesHigh
  | PricesLow
  | -- | All schools recommend nearly the same.
    Agreed
  deriving (Show, Eq, Ord, Enum, Bounded)

lean :: Report -> Lean
lean x
  | gap > 0.005 = PricesHigh
  | gap < -0.005 = PricesLow
  | otherwise = Agreed
  where
    gap = rate PricesFirst - rate JobsFirst
    rate school = bookRateOf school x.inflation x.unemployment

-- | The nearest policy rate that the player can set.
attainable :: Double -> Double
attainable = max (range.lowest / 100) . min (range.highest / 100)
  where
    range = rangeOf PolicyRate

{- | The first argument is what the player can turn or ask for, the second one the
'textbookRates', and the third one the decisions in force. The player sees the
'guideRates' next to it, so the two must agree.
-}
advise :: [Dial] -> Band -> Action -> Report -> Advice
advise dials wanted action x
  | heat >= 1 && slack >= 1.5 && (narrow || abs distance <= near) = Torn
  | heat >= 1 && slack >= 1.5 = Outside
  | pressure > 0.75 && distance < -near =
      if fragile then TightenGently else Tighten
  | pressure < -0.75 && distance >= -near && reading PolicyRate action <= 0.25 =
      EaseOtherwise remedies
  | pressure < -0.75 && distance > near = Ease
  | abs pressure > 0.75 && abs distance > 1 = Overdone
  | abs pressure > 0.75 = Enough
  | abs distance > 1 = Apart
  | otherwise = Wait
  where
    heat = measure Inflation x - 2
    slack = measure Unemployment x - 5
    pressure = heat - 0.5 * slack
    near = 0.25
    -- How far the policy rate is above the guide, or below it if negative.
    distance =
      max (rate - 100 * guide.upper) 0 + min (rate - 100 * guide.lower) 0
    rate = reading PolicyRate action
    guide = attainableBand wanted
    narrow = wanted.lower >= wanted.upper
    remedies =
      filter
        (\dial -> dial `elem` dials && useful dial)
        [ForeignExchange, Spending, PolicyRate, CapitalRule, BondHoldings]
    useful = \case
      ForeignExchange ->
        below ForeignExchange
          && and
            [ f.verdict == Normal || f.side == Below
            | f <- foreignFindings x
            , f.statistic == ExchangeRate
            ]
      -- Both make the banks weaker.
      PolicyRate -> above PolicyRate && soundBanks x
      CapitalRule -> above CapitalRule && soundBanks x
      Spending -> case asked Spending action of
        Just level ->
          level < (askingRange Spending (reading Spending action)).highest
        Nothing -> below Spending
      dial -> below dial
    below dial = reading dial action < (rangeOf dial).highest - 1e-9
    above dial = reading dial action > (rangeOf dial).lowest + 1e-9
    fragile =
      or
        [ f.verdict /= Normal
        | f <- findings x
        , f.statistic `elem` [CapitalAdequacy, FirmDebt]
        ]
