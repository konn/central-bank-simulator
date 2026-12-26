{-# LANGUAGE DeriveAnyClass #-}

{- | Who decides fiscal policy, and how (docs/DESIGN.md §5.6, §5.10).

The economy only ever sees the resulting 'FiscalInput'.
-}
module CentralBank.Fiscal
  ( Authority (..)
  , Temperament (..)
  , moderate
  , fiscal

    -- * The yearly budget of an independent government
  , reliefProbability
  , Relief (..)
  , ReliefKind (..)
  )
where

import Control.DeepSeq (NFData)
import Data.Functor.Identity (Identity)
import Data.MonadicStreamFunction (MSF, arr, mealy)
import GHC.Generics (Generic)
import System.Random.SplitMix (SMGen, nextDouble)

import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params

data Authority
  = -- | The government makes up its own mind; the player's fiscal wishes are ignored.
    IndependentGovernment !Temperament
  | -- | The player runs the central bank and the government as one.
    ConsolidatedGovernment
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

data Temperament = Temperament
  { austerity :: !Double
    -- ^ \(\psi\): how hard spending reacts to a missed deficit target.
  , austerityBegins :: !Double
    -- ^ In years. Spending follows the economy before that.
  , targetDeficit :: !Double
    -- ^ \(\Delta_{\mathrm{tgt}}\), relative to GDP.
  , generosity :: !Double
    -- ^ \(\varphi\): scales the probability of relief. Zero means never.
  , cashPreference :: !Double
    -- ^ Probability that relief is a cash payment rather than a tax cut.
  , rescueZeal :: !Double
    -- ^ \(\iota\)
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

moderate :: Temperament
moderate =
  Temperament
    { austerity = 0
    , austerityBegins = 0
    , targetDeficit = 0.032
    , generosity = 1
    , cashPreference = 0.5
    , rescueZeal = 1
    }

data ReliefKind = CashPayment | TaxCut
  deriving (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving anyclass (NFData)

data Relief = Relief
  { kind :: !ReliefKind
  , size :: !Double
    -- ^ Annual cost relative to GDP.
  , expires :: !Double
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

{- | Probability that a government enacts relief in this year's budget.

It rises with unemployment and with the scarcity of public debt, and falls with
inflation. It never reaches certainty, so relief cannot be counted on.
-}
reliefProbability :: Temperament -> Snapshot -> Double
reliefProbability mind x =
  max 0 . min 0.9 $
    mind.generosity
      * ( 0.1
            + 4 * max 0 (unemployment x - (1 - normalEmployment))
            + 3 * max 0 (0.3 - publicDebtRatio x)
            - 5 * max 0 (x.flow.inflation - 0.04)
        )

{- | Turn what is known about the economy into fiscal policy.

The snapshot is the previous one: the government cannot react within an instant.
-}
fiscal
  :: Authority
  -> Calibration
  -> SMGen
  -> MSF Identity (Maybe Snapshot, FiscalInput) FiscalInput
fiscal ConsolidatedGovernment _ _ = arr snd
fiscal (IndependentGovernment mind) cal gen0 =
  mealy
    step
    ( Office
        { spending = normalSpendingShare
        , measures = []
        , gen = gen0
        , tick = 0
        }
    )
  where
    step (Nothing, _) office = (enact office, office{tick = office.tick + 1})
    step (Just seen, _) office = (enact updated, updated)
      where
        updated =
          (if isBudgetDay then budget mind seen else id)
            office
              { spending =
                  office.spending
                    + timeStep * spendingDrift mind office.spending seen
              , measures = [m | m <- office.measures, m.expires > seen.time]
              , tick = office.tick + 1
              }
        isBudgetDay = office.tick `mod` stepsPerYear == 0
    enact office =
      FiscalInput
        { spendingShare = office.spending
        , taxRate = max 0 (cal.normalTaxRate - total TaxCut)
        , workerRelief = 0.8 * total CashPayment
        , ownerRelief = 0.2 * total CashPayment
        , bankSupport = mind.rescueZeal
        }
      where
        total k = sum [m.size | m <- office.measures, m.kind == k]

data Office = Office
  { spending :: !Double
  , measures :: ![Relief]
  , gen :: !SMGen
  , tick :: !Int
  }

-- | Decide on relief. Always draws the same amount of randomness.
budget :: Temperament -> Snapshot -> Office -> Office
budget mind seen office
  | luck < reliefProbability mind seen =
      decided{measures = relief : office.measures}
  | otherwise = decided
  where
    (luck, g1) = nextDouble office.gen
    (taste, g2) = nextDouble g1
    (ambition, g3) = nextDouble g2
    decided = office{gen = g3}
    size = 0.005 + 0.02 * ambition
    relief
      | taste < mind.cashPreference =
          Relief{kind = CashPayment, size, expires = seen.time + 1}
      | otherwise = Relief{kind = TaxCut, size, expires = seen.time + 2}

-- | Cut or raise spending towards the deficit target, within political limits.
spendingDrift :: Temperament -> Double -> Snapshot -> Double
spendingDrift mind spending seen
  | seen.time < mind.austerityBegins = 0
  | wanted < 0 = wanted * room (spending - 0.15)
  | otherwise = wanted * room (0.28 - spending)
  where
    wanted =
      -( mind.austerity
           * (seen.flow.deficit / seen.flow.nominalOutput - mind.targetDeficit)
       )
    room distance = max 0 (min 1 (distance / 0.02))
