{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DerivingVia #-}

-- | The state vector of the economy (docs/DESIGN.md §4) and its integrator.
module CentralBank.Economy.State
  ( State (..)
  , rungeKutta4
  , isFinite
  )
where

import Control.DeepSeq (NFData)
import GHC.Generics (Generic, Generic1, Generically1 (..))

{- | The state variables, or their time derivatives. Money amounts are nominal.

@owner@ is the asset-owning class; @worker@ is the wage-earning class.
-}
data State a = State
  { capital :: !a
  , productivity :: !a
  , labourForce :: !a
  , wage :: !a
  , priceLevel :: !a
  , firmDebt :: !a
  , bankEquity :: !a
  , publicDebt :: !a
  , workerBonds :: !a
  , ownerBonds :: !a
  , centralBankBonds :: !a
  , workerDeposits :: !a
  , ownerDeposits :: !a
  , ownerCash :: !a
  , publicStake :: !a
    -- ^ Public money put into the banks and not yet repaid.
  , exchangeRate :: !a
    -- ^ The price of foreign money, so that the currency is weaker when it is higher.
  , foreignPrices :: !a
  , foreignReserves :: !a
    -- ^ Foreign money of the central bank, at its present value.
  , reserveMoney :: !a
    -- ^ What the central bank has paid for it, which is still in the banks' accounts.
  , foreignDeposits :: !a
    -- ^ What foreigners have in the banks. Negative if they owe instead.
  , averageBondRate :: !a
  , expectedPolicyRate :: !a
  , workerExpectedIncome :: !a
  , ownerExpectedIncome :: !a
  , foreseenTaxes :: !a
    -- ^ The recent deficit beyond what keeps public debt in line with GDP, which somebody
    -- will have to pay for if debt is to return to its usual level.
  , expectedInflation :: !a
  , confidence :: !a
  , priceTrust :: !a
  , jobTrust :: !a
  , financeTrust :: !a
  , financeUnrest :: !a
  , priceUnrest :: !a
  , jobUnrest :: !a
  , doubt :: !a
    -- ^ How far investors have lost faith in public debt. Nobody buys it at 1.
  }
  deriving (Show, Eq, Functor, Foldable, Traversable, Generic, Generic1)
  deriving anyclass (NFData)
  deriving (Applicative) via Generically1 State

-- | One step of the classical fourth-order Runge–Kutta method.
rungeKutta4
  :: Double -> (State Double -> State Double) -> State Double -> State Double
rungeKutta4 h f s = combine <$> s <*> k1 <*> k2 <*> k3 <*> k4
  where
    k1 = f s
    k2 = f (along (h / 2) k1)
    k3 = f (along (h / 2) k2)
    k4 = f (along h k3)
    along step slope = (\x d -> x + step * d) <$> s <*> slope
    combine x a b c d = x + h / 6 * (a + 2 * b + 2 * c + d)

isFinite :: Double -> Bool
isFinite x = not (isNaN x || isInfinite x)
