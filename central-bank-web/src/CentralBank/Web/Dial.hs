-- | The instruments on the desk of the governor, as adjustable numbers.
module CentralBank.Web.Dial
  ( Dial (..)
  , dialsFor
  , requestsFor
  , dialOf
  , asked
  , ask
  , askingRange
  , isSpecial
  , Range (..)
  , rangeOf
  , reading
  , turn
  )
where

import CentralBank.Council (Claim (..))
import CentralBank.Countries (Mandate (..))
import CentralBank.Economy.Dynamics
import CentralBank.Simulation (Action (..), Appeal (..))

data Dial
  = PolicyRate
  | BondHoldings
  | -- | Buying foreign money, or selling it. Only for countries that trade.
    ForeignExchange
  | EmergencyLoans
  | ReserveInterest
  | CapitalRule
  | Spending
  | Tax
  | WorkerPayments
  | OwnerPayments
  | PublicJobs
  | BankSupport
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | What the player decides alone. The first argument is whether the country trades.
dialsFor :: Bool -> Mandate -> [Dial]
dialsFor trades mandate =
  filter (\dial -> trades || dial /= ForeignExchange) $ case mandate of
    CentralBankOnly -> [PolicyRate .. CapitalRule]
    CentralBankWithInfluence -> [PolicyRate .. CapitalRule]
    WholeGovernment -> [minBound .. maxBound]

-- | What a demand of the government is about.
dialOf :: Claim -> Dial
dialOf = \case
  LowerRate -> PolicyRate
  HigherRate -> PolicyRate
  MoreBonds -> BondHoldings
  FewerBonds -> BondHoldings
  LooserBanks -> CapitalRule
  StricterBanks -> CapitalRule
  LeanerReserves -> ReserveInterest

-- | What the player can ask the government for.
requestsFor :: Mandate -> [Dial]
requestsFor = \case
  CentralBankWithInfluence -> [Spending, Tax, BankSupport]
  _ -> []

-- | Instruments that a beginner can leave alone in normal times.
isSpecial :: Dial -> Bool
isSpecial = (`elem` [EmergencyLoans, ReserveInterest, CapitalRule])

data Range = Range{lowest, highest, notch :: !Double}
  deriving (Show, Eq)

-- | In the units of 'reading'.
rangeOf :: Dial -> Range
rangeOf = \case
  PolicyRate -> Range (-2) 20 0.25
  BondHoldings -> Range 0 90 1
  ForeignExchange -> Range (-5) 5 0.25
  EmergencyLoans -> Range 0 100 10
  ReserveInterest -> Range 0 100 5
  CapitalRule -> Range 8 16 0.5
  Spending -> Range 10 35 0.5
  Tax -> Range 5 50 0.5
  WorkerPayments -> Range 0 10 0.25
  OwnerPayments -> Range 0 10 0.25
  PublicJobs -> Range 0 100 5
  BankSupport -> Range 0 4 0.5

-- | The level that the player asks the government for, in the units of 'reading'.
asked :: Dial -> Action -> Maybe Double
asked dial action = case dial of
  Spending -> (100 *) <$> action.appeal.askedSpending
  Tax -> (100 *) <$> action.appeal.askedTaxes
  BankSupport -> action.appeal.askedBankSupport
  _ -> Nothing

-- | Ask for a level, or leave the matter to the government.
ask :: Dial -> Maybe Double -> Action -> Action
ask dial wanted action = case dial of
  Spending -> action{appeal = appeal{askedSpending = (/ 100) <$> level}}
  Tax -> action{appeal = appeal{askedTaxes = (/ 100) <$> level}}
  BankSupport -> action{appeal = appeal{askedBankSupport = level}}
  _ -> action
  where
    appeal = action.appeal
    range = rangeOf dial
    level = max range.lowest . min range.highest <$> wanted

-- | The levels worth asking for, given the usual one.
askingRange :: Dial -> Double -> Range
askingRange dial usual = case dial of
  BankSupport -> range
  _ -> range{lowest = middle - 5, highest = middle + 5}
  where
    range = rangeOf dial
    middle = range.notch * fromIntegral (round (usual / range.notch) :: Int)

-- | In per cent, except for 'BankSupport', which is a plain multiplier.
reading :: Dial -> Action -> Double
reading dial Action{policy, wishes} = case dial of
  PolicyRate -> 100 * policy.policyRate
  BondHoldings -> 100 * policy.bondShareTarget
  ForeignExchange -> 100 * policy.intervention
  EmergencyLoans -> 100 * policy.emergencyLending
  ReserveInterest -> 100 * policy.reserveRemuneration
  CapitalRule -> 100 * policy.capitalRequirement
  Spending -> 100 * wishes.spendingShare
  Tax -> 100 * wishes.taxRate
  WorkerPayments -> 100 * wishes.workerRelief
  OwnerPayments -> 100 * wishes.ownerRelief
  PublicJobs -> 100 * wishes.jobGuarantee
  BankSupport -> wishes.bankSupport

-- | Set a dial, in the units of 'reading'. Values off the scale stop at its end.
turn :: Dial -> Double -> Action -> Action
turn dial wanted Action{policy, wishes, appeal} = case dial of
  PolicyRate -> Action{policy = policy{policyRate = share}, wishes, appeal}
  BondHoldings ->
    Action{policy = policy{bondShareTarget = share}, wishes, appeal}
  ForeignExchange ->
    Action{policy = policy{intervention = share}, wishes, appeal}
  EmergencyLoans ->
    Action{policy = policy{emergencyLending = share}, wishes, appeal}
  ReserveInterest ->
    Action{policy = policy{reserveRemuneration = share}, wishes, appeal}
  CapitalRule ->
    Action{policy = policy{capitalRequirement = share}, wishes, appeal}
  Spending -> Action{policy, wishes = wishes{spendingShare = share}, appeal}
  Tax -> Action{policy, wishes = wishes{taxRate = share}, appeal}
  WorkerPayments ->
    Action{policy, wishes = wishes{workerRelief = share}, appeal}
  OwnerPayments -> Action{policy, wishes = wishes{ownerRelief = share}, appeal}
  PublicJobs -> Action{policy, wishes = wishes{jobGuarantee = share}, appeal}
  BankSupport -> Action{policy, wishes = wishes{bankSupport = level}, appeal}
  where
    range = rangeOf dial
    level = max range.lowest (min range.highest wanted)
    share = level / 100
