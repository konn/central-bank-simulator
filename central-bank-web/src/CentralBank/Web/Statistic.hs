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
  | -- | What is left until nobody buys public debt.
    DebtCredit
  | FirmDebt
  | CapitalAdequacy
  | BondShare
  | PublicStake
  | ReserveCover
  | -- | The price of foreign money. 100 is usual, and more is a weaker currency.
    ExchangeRate
  | CurrentAccount
  | ForeignReserves
  | -- | 100 is what it was when the records began, after allowing for growth.
    SharePrices
  | LandPrices
  | WorkerIncome
  | WorkerWealth
  | Trust
  | TrustInPrices
  | TrustInJobs
  | TrustInFinance
  | -- | What is left until the regime falls.
    Stability
  | UnrestOverBanks
  | UnrestOverPrices
  | UnrestOverJobs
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
    DebtCredit -> x.debtCredit
    FirmDebt -> x.firmDebt
    CapitalAdequacy -> x.capitalAdequacy
    BondShare -> x.centralBankBondShare
    PublicStake -> x.publicStake
    ReserveCover -> x.reserveCover
    ExchangeRate -> x.exchangeRate
    CurrentAccount -> x.currentAccount
    ForeignReserves -> x.foreignReserves
    SharePrices -> x.sharePrices
    LandPrices -> x.landPrices
    WorkerIncome -> x.workerIncomeShare
    WorkerWealth -> x.workerWealthShare
    Trust -> x.trust
    TrustInPrices -> x.trustInPrices
    TrustInJobs -> x.trustInJobs
    TrustInFinance -> x.trustInFinance
    Stability ->
      max 0 (1 - x.unrestOverBanks - x.unrestOverPrices - x.unrestOverJobs)
    UnrestOverBanks -> x.unrestOverBanks
    UnrestOverPrices -> x.unrestOverPrices
    UnrestOverJobs -> x.unrestOverJobs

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
  CurrentAccount -> quarterly
  LandPrices -> quarterly
  WorkerIncome -> quarterly
  WorkerWealth -> quarterly
  _ -> 0
