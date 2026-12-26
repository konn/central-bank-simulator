-- | The published statistics that the interface talks about, in per cent.
module CentralBank.Web.Statistic
  ( Statistic (..)
  , measure
  )
where

import CentralBank.Report (Report (..))

data Statistic
  = Inflation
  | Unemployment
  | OutputGap
  | LongRate
  | LoanRate
  | Deficit
  | PublicInterest
  | PublicDebt
  | FirmDebt
  | CapitalAdequacy
  | BondShare
  | PublicStake
  | Trust
  | TrustInPrices
  | TrustInJobs
  | TrustInFinance
  deriving (Show, Eq, Ord, Enum, Bounded)

measure :: Statistic -> Report -> Double
measure statistic x =
  100 * case statistic of
    Inflation -> x.inflation
    Unemployment -> x.unemployment
    OutputGap -> x.outputGap
    LongRate -> x.longRate
    LoanRate -> x.loanRate
    Deficit -> x.deficit
    PublicInterest -> x.publicInterest
    PublicDebt -> x.publicDebt
    FirmDebt -> x.firmDebt
    CapitalAdequacy -> x.capitalAdequacy
    BondShare -> x.centralBankBondShare
    PublicStake -> x.publicStake
    Trust -> x.trust
    TrustInPrices -> x.trustInPrices
    TrustInJobs -> x.trustInJobs
    TrustInFinance -> x.trustInFinance
