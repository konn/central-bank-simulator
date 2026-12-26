-- | The instruments on the desk of the governor, as adjustable numbers.
module CentralBank.Web.Dial
  ( Dial (..)
  , dialsFor
  , requestsFor
  , isSpecial
  , Range (..)
  , rangeOf
  , reading
  , turn
  )
where

import CentralBank.Countries (Mandate (..))
import CentralBank.Economy.Dynamics
import CentralBank.Simulation (Action (..))

data Dial
  = PolicyRate
  | BondHoldings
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

-- | What the player decides alone.
dialsFor :: Mandate -> [Dial]
dialsFor = \case
  CentralBankOnly -> [PolicyRate .. CapitalRule]
  CentralBankWithInfluence -> [PolicyRate .. CapitalRule]
  WholeGovernment -> [minBound .. maxBound]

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
  PolicyRate -> Range 0 20 0.25
  BondHoldings -> Range 0 90 1
  EmergencyLoans -> Range 0 100 10
  ReserveInterest -> Range 0 100 5
  CapitalRule -> Range 8 16 0.5
  Spending -> Range 10 35 0.5
  Tax -> Range 5 50 0.5
  WorkerPayments -> Range 0 10 0.25
  OwnerPayments -> Range 0 10 0.25
  PublicJobs -> Range 0 100 5
  BankSupport -> Range 0 4 0.5

-- | In per cent, except for 'BankSupport', which is a plain multiplier.
reading :: Dial -> Action -> Double
reading dial Action{policy, wishes} = case dial of
  PolicyRate -> 100 * policy.policyRate
  BondHoldings -> 100 * policy.bondShareTarget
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
turn dial wanted Action{policy, wishes} = case dial of
  PolicyRate -> Action{policy = policy{policyRate = share}, wishes}
  BondHoldings -> Action{policy = policy{bondShareTarget = share}, wishes}
  EmergencyLoans -> Action{policy = policy{emergencyLending = share}, wishes}
  ReserveInterest ->
    Action{policy = policy{reserveRemuneration = share}, wishes}
  CapitalRule -> Action{policy = policy{capitalRequirement = share}, wishes}
  Spending -> Action{policy, wishes = wishes{spendingShare = share}}
  Tax -> Action{policy, wishes = wishes{taxRate = share}}
  WorkerPayments -> Action{policy, wishes = wishes{workerRelief = share}}
  OwnerPayments -> Action{policy, wishes = wishes{ownerRelief = share}}
  PublicJobs -> Action{policy, wishes = wishes{jobGuarantee = share}}
  BankSupport -> Action{policy, wishes = wishes{bankSupport = level}}
  where
    range = rangeOf dial
    level = max range.lowest (min range.highest wanted)
    share = level / 100
