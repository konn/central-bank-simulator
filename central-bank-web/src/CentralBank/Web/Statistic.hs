-- | The published statistics that the interface talks about, in per cent.
module CentralBank.Web.Statistic
  ( Statistic (..)
  , measure
  , delayOf
  )
where

import CentralBank.Report (Report (..))
import CentralBank.Survey (Precision (..), monthly, quarterly)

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

-- | How many time steps pass until a figure is published for the first time.
delayOf :: Precision -> Statistic -> Int
delayOf Exact _ = 0
delayOf Surveyed statistic = case statistic of
  Inflation -> monthly
  Unemployment -> monthly
  OutputGap -> quarterly
  Deficit -> quarterly
  PublicInterest -> quarterly
  PublicDebt -> quarterly
  FirmDebt -> quarterly
  PublicStake -> quarterly
  _ -> 0
