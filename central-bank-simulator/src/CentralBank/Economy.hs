{-# LANGUAGE DeriveAnyClass #-}

-- | The economy as a signal function, and the conditions under which it falls apart.
module CentralBank.Economy
  ( -- * Signal function
    economy

    -- * Its hidden state
  , Progress (..)
  , founded
  , carryOn
  , snapshotAt
  , resumeFrom

    -- * Time
  , timeStep
  , stepsPerYear

    -- * Observations of the true state
  , Snapshot (..)
  , outputGap
  , unemployment
  , publicDebtRatio
  , firmDebtRatio
  , capitalAdequacy
  , unrest
  , sound
  , balanceSheetError
  , sectoralBalanceError

    -- * Defeat
  , Outcome (..)
  , Collapse (..)
  , Upheaval (..)
  , Regime (..)
  , Breakdown (..)
  )
where

import Control.DeepSeq (NFData)
import Data.Functor.Identity (Identity)
import Data.Maybe (fromMaybe, isJust)
import Data.MonadicStreamFunction (MSF, mealy)
import GHC.Generics (Generic)

import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params
import CentralBank.Economy.State
import CentralBank.Keep (Keep)

stepsPerYear :: Int
stepsPerYear = 48

-- | The fixed integration step, in years.
timeStep :: Double
timeStep = 1 / fromIntegral stepsPerYear

-- | The true state of the economy at one instant. Never show this to the player directly.
data Snapshot = Snapshot
  { time :: !Double
    -- ^ Years since the player took office. Negative before that.
  , inputs :: !Inputs
  , state :: !(State Double)
  , flow :: !Flows
  , banksResolved :: !Bool
    -- ^ Whether the banks were resolved at this very instant.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

-- | Output relative to output at normal employment, minus one.
outputGap :: Snapshot -> Double
outputGap x =
  x.flow.realOutput
    / (x.state.productivity * x.state.labourForce * normalEmployment)
    - 1

-- | Includes neither private nor guaranteed public jobs.
unemployment :: Snapshot -> Double
unemployment x = 1 - x.flow.employmentRate - x.flow.guaranteedShare

publicDebtRatio, firmDebtRatio, capitalAdequacy, unrest :: Snapshot -> Double
publicDebtRatio x = x.state.publicDebt / x.flow.nominalOutput
firmDebtRatio x = x.state.firmDebt / x.flow.nominalOutput
capitalAdequacy x = x.state.bankEquity / x.state.firmDebt
unrest x = x.state.financeUnrest + x.state.priceUnrest + x.state.jobUnrest

-- | Assets minus liabilities of the banks, relative to GDP. Zero up to rounding (§3.4).
balanceSheetError :: Snapshot -> Double
balanceSheetError Snapshot{state = s, flow = f} =
  ( (f.reserves + s.firmDebt + f.bankBonds)
      - ( s.workerDeposits
            + s.ownerDeposits
            + s.foreignDeposits
            + s.bankEquity
            + f.emergencyLoans
        )
  )
    / f.nominalOutput

-- | Public borrowing minus the net lending of everybody else, relative to GDP. Zero up to
-- rounding (§3.4).
sectoralBalanceError :: Snapshot -> Double
sectoralBalanceError Snapshot{state = s, flow = f} =
  (f.debtIssue - (households + firms + banks - f.currentAccount))
    / f.nominalOutput
  where
    households =
      f.workerNetIncome
        + f.ownerNetIncome
        - s.priceLevel * (f.workerConsumption + f.ownerConsumption)
    firms =
      f.firmProfit
        + f.investmentGrants
        - f.firmDividend
        - s.priceLevel * f.realInvestment
    banks = f.bankProfit + f.defaults - f.bankDividend + f.capitalInjection

-- | Whether social unrest can bring the regime down.
data Regime
  = Overthrowable
  | -- | For free experiments: unrest still builds up, but only an economic breakdown ends the run.
    Unshakeable
  deriving (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving anyclass (NFData)

data Outcome
  = Running !Snapshot
  | -- | The game is over. Carries the last state that was still meaningful.
    Collapsed !Collapse !Snapshot
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

data Collapse
  = -- | Society gave out before the economy did.
    Overthrown !Upheaval
  | -- | The economy left the range in which the model means anything.
    BrokenDown !Breakdown
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

-- | How the regime falls, by the dominant source of unrest.
data Upheaval = Coup | Assassination | Revolution
  deriving (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving anyclass (NFData, Keep)

data Breakdown
  = -- | Prices more than double, or more than halve, within a year.
    RunawayPrices
  | -- | Hardly any public debt is left for the financial system to work with.
    BondMarketVanished
  | -- | Nobody buys public debt any more, so the government cannot pay.
    DebtRepudiated
  | -- | Some quantity is no longer a finite number.
    Ungovernable
  deriving (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving anyclass (NFData, Keep)

{- | Simulate the economy from its calibrated initial state.

Each output describes the instant at which the corresponding input starts to
apply. Once the economy has collapsed, the output no longer changes.
-}
economy
  :: Regime
  -> Params
  -> Calibration
  -> Int
  -- ^ How many steps after time zero the simulation starts. May be negative.
  -> State Double
  -- ^ Initial state.
  -> MSF Identity Inputs Outcome
economy regime q cal start =
  mealy (carryOn regime q cal) . founded start

-- | Before the first step.
founded :: Int -> State Double -> Progress
founded start initial = Alive start False initial Nothing

-- | One step of an 'economy'.
carryOn
  :: Regime
  -> Params
  -> Calibration
  -> Inputs
  -> Progress
  -> (Outcome, Progress)
carryOn regime q cal inputs = \case
  Dead collapse lastSeen ->
    (Collapsed collapse lastSeen, Dead collapse lastSeen)
  Alive tick banksResolved s previous -> case collapseOf regime now of
    Just collapse ->
      let lastSeen = if sound now then now else fromMaybe now previous
       in (Collapsed collapse lastSeen, Dead collapse lastSeen)
    Nothing -> (Running now, resumeFrom q cal tick now)
    where
      now = snapshotAt q cal tick banksResolved inputs s

-- | Everything there is to know at the given tick.
snapshotAt
  :: Params -> Calibration -> Int -> Bool -> Inputs -> State Double -> Snapshot
snapshotAt q cal tick banksResolved inputs s =
  Snapshot
    { time = fromIntegral tick * timeStep
    , inputs
    , state = s
    , flow = flows q cal inputs s
    , banksResolved
    }

-- | How things go on after what was seen at the given tick.
resumeFrom :: Params -> Calibration -> Int -> Snapshot -> Progress
resumeFrom q cal tick now =
  Alive (tick + 1) (isJust resolved) (fromMaybe integrated resolved) (Just now)
  where
    integrated = rungeKutta4 timeStep (derivative q cal now.inputs) now.state
    resolved = resolveBanks integrated

data Progress
  = -- | The next tick, whether the banks have just been resolved, the state at that tick,
    -- and what was seen before.
    Alive !Int !Bool !(State Double) !(Maybe Snapshot)
  | Dead !Collapse !Snapshot
  deriving (Show)

-- | Whether the numbers mean anything.
sound :: Snapshot -> Bool
sound x =
  all isFinite x.state
    && all
      isFinite
      [x.flow.nominalOutput, x.flow.inflation, x.flow.debtIssue, x.flow.trust]
    && x.flow.nominalOutput > 0

collapseOf :: Regime -> Snapshot -> Maybe Collapse
collapseOf regime x
  | not (sound x) = Just (BrokenDown Ungovernable)
  | regime == Overthrowable && unrest x >= 1 = Just (Overthrown upheaval)
  | abs x.flow.inflation > log 2 = Just (BrokenDown RunawayPrices)
  | publicDebtRatio x < 0.02 = Just (BrokenDown BondMarketVanished)
  | x.state.doubt >= 1 = Just (BrokenDown DebtRepudiated)
  | otherwise = Nothing
  where
    s = x.state
    upheaval
      | s.financeUnrest >= max s.priceUnrest s.jobUnrest = Coup
      | s.priceUnrest >= s.jobUnrest = Assassination
      | otherwise = Revolution
