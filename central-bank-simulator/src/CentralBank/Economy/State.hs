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
import Linear.Vector (Additive, (*^), (^+^))

import CentralBank.Keep (Keep)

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
  deriving (Applicative) via Generically1 State
  deriving anyclass (NFData, Additive, Keep)

-- | One step of the classical fourth-order Runge–Kutta method. Kept games are replayed, so that even
-- the order of the additions matters to them.
rungeKutta4 :: (Additive f, Fractional a) => a -> (f a -> f a) -> f a -> f a
rungeKutta4 h f x = x ^+^ (h / 6) *^ (k1 ^+^ 2 *^ k2 ^+^ 2 *^ k3 ^+^ k4)
  where
    k1 = f x
    k2 = f (x ^+^ (h / 2) *^ k1)
    k3 = f (x ^+^ (h / 2) *^ k2)
    k4 = f (x ^+^ h *^ k3)
{-# INLINE rungeKutta4 #-}

isFinite :: Double -> Bool
isFinite x = not (isNaN x || isInfinite x)
