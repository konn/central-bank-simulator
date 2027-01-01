{-# LANGUAGE DeriveAnyClass #-}

{- | What the public knows about the economy.

This is the only view of the economy that the user interface may show outside
spoiler mode. "CentralBank.Survey" adds delays, errors and revisions.
-}
module CentralBank.Report
  ( Report (..)
  , publish

    -- * Social unrest
  , Alarm (..)
  , alarmOf

    -- * News
  , Event (..)
  , happenings
  , scarceReserves
  )
where

import Control.DeepSeq (NFData)
import GHC.Generics (Generic)

import CentralBank.Bubble (Craze, Fad)
import CentralBank.Council (Turn)
import CentralBank.Disturbance (IncidentKind, SupplyShock, shortageAt)
import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.State (State (..))
import CentralBank.Fiscal (Authority (..), Party, ReliefKind (..))
import CentralBank.Keep (Keep)
import CentralBank.Wages (Stage)

-- | All ratios are fractions, not percentages. Amounts are relative to GDP.
data Report = Report
  { time :: !Double
    -- ^ Years since the player took office. Negative before that.
  , policyRate, longRate, loanRate :: !Double
  , centralBankBondShare :: !Double
  , inflation :: !Double
  , unemployment :: !Double
  , outputGap :: !Double
  , publicDebt, deficit, publicInterest :: !Double
  , firmDebt :: !Double
  , capitalAdequacy :: !Double
  , creditSupply :: !Double
    -- ^ From 0 (banks do not lend) to 1.
  , trust :: !Double
  , trustInPrices, trustInJobs, trustInFinance :: !Double
    -- ^ How much each field contributes to 'trust', which is their sum.
  , unrestOverBanks, unrestOverPrices, unrestOverJobs :: !Double
    -- ^ Social unrest by cause. The regime falls when the sum reaches 1.
  , alarm :: !Alarm
  , debtCredit :: !Double
    -- ^ How far investors still trust public debt. Nobody buys it at 0.
  , debtAlarm :: !Alarm
  , spendingShare, taxRate, workerRelief, ownerRelief :: !Double
  , investmentSupport :: !Double
    -- ^ Share of the cost of investment. Negative if investment is taxed.
  , publicStake :: !Double
    -- ^ Public money that the banks have not paid back yet.
  , reserveCover, emergencyLoans :: !Double
    -- ^ Relative to deposits.
  , jobGuarantee :: !Double
  , exchangeRate :: !Double
    -- ^ The price of foreign money, relative to its usual level.
  , currentAccount, foreignReserves, intervention :: !Double
  , sharePrices, landPrices :: !Double
    -- ^ Relative to the size of the economy. One is what they were when the records began.
  , workerIncomeShare, workerWealthShare :: !Double
    -- ^ What workers have of the net income and the wealth of all households.
  , approval :: !(Maybe Double)
    -- ^ How many people support the government, according to the opinion polls. 'Nothing'
    -- unless it bargains with the governor.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

-- | Exact figures for an instant.
-- | Everything but the 'approval', which the state of the economy does not tell.
publish :: Snapshot -> Report
publish x =
  Report
    { time = x.time
    , policyRate = x.inputs.policy.policyRate
    , longRate = x.flow.longRate
    , loanRate = x.flow.loanRate
    , centralBankBondShare = x.state.centralBankBonds / x.state.publicDebt
    , inflation = x.flow.inflation
    , unemployment = unemployment x
    , outputGap = outputGap x
    , publicDebt = publicDebtRatio x
    , deficit = x.flow.deficit / x.flow.nominalOutput
    , publicInterest = x.flow.publicInterest / x.flow.nominalOutput
    , firmDebt = firmDebtRatio x
    , capitalAdequacy = capitalAdequacy x
    , creditSupply = x.flow.creditSupply
    , trust = x.flow.trust
    , trustInPrices = priceWeight * x.state.priceTrust
    , trustInJobs = jobWeight * x.state.jobTrust
    , trustInFinance = financeWeight * x.state.financeTrust
    , unrestOverBanks = x.state.financeUnrest
    , unrestOverPrices = x.state.priceUnrest
    , unrestOverJobs = x.state.jobUnrest
    , alarm = alarmOf (unrest x)
    , debtCredit = max 0 (1 - x.state.doubt)
    , debtAlarm = alarmOf x.state.doubt
    , spendingShare = x.inputs.fiscal.spendingShare
    , taxRate = x.inputs.fiscal.taxRate
    , workerRelief = x.inputs.fiscal.workerRelief
    , ownerRelief = x.inputs.fiscal.ownerRelief
    , investmentSupport = x.inputs.fiscal.investmentSupport
    , publicStake = x.state.publicStake / x.flow.nominalOutput
    , reserveCover = x.flow.reserveCover
    , emergencyLoans = x.flow.emergencyLoans / deposits
    , jobGuarantee = x.inputs.fiscal.jobGuarantee
    , exchangeRate = x.state.exchangeRate
    , currentAccount = x.flow.currentAccount / x.flow.nominalOutput
    , foreignReserves = x.state.foreignReserves / x.flow.nominalOutput
    , intervention = x.flow.intervening / x.flow.nominalOutput
    , sharePrices = x.inputs.markets.shares.price
    , landPrices = x.inputs.markets.land.price
    , workerIncomeShare =
        x.flow.workerNetIncome
          / (x.flow.workerNetIncome + x.flow.ownerNetIncome)
    , workerWealthShare = workerWealth / (workerWealth + ownerWealth)
    , approval = Nothing
    }
  where
    deposits =
      x.state.workerDeposits + x.state.ownerDeposits + x.state.foreignDeposits
    workerWealth = x.state.workerDeposits + x.state.workerBonds
    ownerWealth = x.state.ownerDeposits + x.state.ownerBonds + x.state.ownerCash

-- | How visible social unrest (§5.11), or doubt about public debt (§5.18), has become. How
-- fast it grows in this country stays hidden.
data Alarm = Quiet | Warning | Emergency
  deriving (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving anyclass (NFData, Keep)

alarmOf :: Double -> Alarm
alarmOf level
  | level >= 0.6 = Emergency
  | level >= 0.3 = Warning
  | otherwise = Quiet

data Event
  = -- | With the annual cost relative to GDP, or the cut in the tax rate.
    ReliefEnacted !ReliefKind !Double
  | ReliefExpired !ReliefKind
  | ShortageBegan
  | ShortageEnded
  | BailoutBegan
  | BailoutRepaid
  | BanksFailed
  | -- | Banks have to borrow from the central bank.
    ReservesRanShort
  | ReservesRestored
  | -- | The central bank can hardly support the currency any more.
    ForeignReservesRanLow
  | AlarmRaised !Alarm
  | -- | Investors turn away from public debt.
    DebtDoubted !Alarm
  | Happened !IncidentKind
  | -- | People are excited about something. Whether that matters, nobody can tell yet.
    Raving !Fad !Craze
  | -- | Workers demand higher wages, or have come to terms.
    Rallied !Stage
  | GovernmentFormed !Party
  | -- | In the council with the government.
    Negotiated !Turn
  | -- | People have changed because of what they went through (§5.20). Tells whether the
    -- habit has become stronger than it was at first, or weaker.
    Changed !Habit !Bool
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

-- | Foreign reserves, relative to GDP, below which the newspapers worry.
scarceReserves :: Double
scarceReserves = 0.03

-- | How far a habit has to change before people notice.
noticed :: Double
noticed = 0.5

{- | What the newspapers write about, given two successive states. Incidents and
changes of government are not included, because a state does not reveal them.
-}
happenings :: Authority -> [SupplyShock] -> Snapshot -> Snapshot -> [Event]
happenings authority shocks old new =
  concat
    [ case authority of
        IndependentGovernment _ -> cash <> taxes
        PersuadableGovernment _ -> cash <> taxes
        BargainingGovernment _ -> cash <> taxes
        -- Nobody has to tell the player about the player's own decisions.
        ConsolidatedGovernment -> []
    , [ShortageBegan | not (short old), short new]
    , [ShortageEnded | short old, not (short new)]
    , [BailoutBegan | not (bailedOut old), bailedOut new]
    , [BailoutRepaid | bailedOut old, not (bailedOut new), not new.banksResolved]
    , [BanksFailed | new.banksResolved]
    , [ReservesRanShort | not (illiquid old), illiquid new]
    , [ReservesRestored | illiquid old, not (illiquid new)]
    , [ForeignReservesRanLow | not (depleted old), depleted new]
    , [ Changed habit stronger
      | habit <- [minBound .. maxBound]
      , stronger <- [True, False]
      , let reached x =
              (if stronger then id else negate) (degreeOf habit x.inputs.habits)
                >= noticed
      , not (reached old)
      , reached new
      ]
    ]
  where
    short x = shortageAt shocks x.time
    illiquid x = x.flow.emergencyLoans > 1e-3 * x.flow.nominalOutput
    -- A country without trade never had any, so that they cannot run low there.
    depleted x =
      x.state.foreignReserves < scarceReserves * x.flow.nominalOutput
    bailedOut x = x.state.publicStake > 1e-4 * x.state.firmDebt
    -- Below the smallest relief, and above what persuasion achieves in one step.
    noticeable = 0.003
    cash = changes CashPayment (relief new - relief old)
    taxes =
      changes TaxCut (old.inputs.fiscal.taxRate - new.inputs.fiscal.taxRate)
    relief x = x.inputs.fiscal.workerRelief + x.inputs.fiscal.ownerRelief
    changes kind size
      | size > noticeable = [ReliefEnacted kind size]
      | size < -noticeable = [ReliefExpired kind]
      | otherwise = []
