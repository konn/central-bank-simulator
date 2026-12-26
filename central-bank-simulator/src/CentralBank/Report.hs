{-# LANGUAGE DeriveAnyClass #-}

{- | What the public knows about the economy.

This is the only view of the economy that the user interface may show outside
spoiler mode. For now reports are immediate and exact; the delays, errors and
revisions of docs/DESIGN.md §8.1 will be added here.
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
  )
where

import Control.DeepSeq (NFData)
import GHC.Generics (Generic)

import CentralBank.Disturbance (IncidentKind, SupplyShock, shortageAt)
import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.State (State (..))
import CentralBank.Fiscal (Authority (..), Party, ReliefKind (..))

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
  , alarm :: !Alarm
  , spendingShare, taxRate, workerRelief, ownerRelief :: !Double
  , investmentSupport :: !Double
    -- ^ Share of the cost of investment. Negative if investment is taxed.
  , publicStake :: !Double
    -- ^ Public money that the banks have not paid back yet.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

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
    , alarm = alarmOf (unrest x)
    , spendingShare = x.inputs.fiscal.spendingShare
    , taxRate = x.inputs.fiscal.taxRate
    , workerRelief = x.inputs.fiscal.workerRelief
    , ownerRelief = x.inputs.fiscal.ownerRelief
    , investmentSupport = x.inputs.fiscal.investmentSupport
    , publicStake = x.state.publicStake / x.flow.nominalOutput
    }

-- | How visible social unrest has become (§5.11). The exact level stays hidden.
data Alarm = Quiet | Warning | Emergency
  deriving (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving anyclass (NFData)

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
  | AlarmRaised !Alarm
  | Happened !IncidentKind
  | GovernmentFormed !Party
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

{- | What the newspapers write about, given two successive states. Incidents and
changes of government are not included, because a state does not reveal them.
-}
happenings :: Authority -> [SupplyShock] -> Snapshot -> Snapshot -> [Event]
happenings authority shocks old new =
  concat
    [ case authority of
        IndependentGovernment _ -> cash <> taxes
        -- Nobody has to tell the player about the player's own decisions.
        ConsolidatedGovernment -> []
    , [ShortageBegan | not (short old), short new]
    , [ShortageEnded | short old, not (short new)]
    , [BailoutBegan | not (bailedOut old), bailedOut new]
    , [BailoutRepaid | bailedOut old, not (bailedOut new), not new.banksResolved]
    , [BanksFailed | new.banksResolved]
    ]
  where
    short x = shortageAt shocks x.time
    bailedOut x = x.state.publicStake > 1e-4 * x.state.firmDebt
    cash = changes CashPayment (relief new - relief old)
    taxes =
      changes TaxCut (old.inputs.fiscal.taxRate - new.inputs.fiscal.taxRate)
    relief x = x.inputs.fiscal.workerRelief + x.inputs.fiscal.ownerRelief
    changes kind size
      | size > 1e-9 = [ReliefEnacted kind size]
      | size < -1e-9 = [ReliefExpired kind]
      | otherwise = []
