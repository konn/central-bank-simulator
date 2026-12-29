{-# LANGUAGE DeriveAnyClass #-}

-- | The countries that can be governed in the sandbox.
module CentralBank.Countries
  ( Country (..)
  , Mandate (..)
  , countriesFor
  , sandbox
  , empowered
  , trading
  , bargaining
  , learning
  , welcoming
  , debating
  , gossipy
  , organising
  , following
  , predecessorYears
  )
where

import Control.DeepSeq (NFData)
import GHC.Generics (Generic)

import CentralBank.Disturbance (Volatility)
import CentralBank.Economy (Regime)
import CentralBank.Economy.Params (Doctrine, Params (..), opened)
import CentralBank.Fiscal
import CentralBank.Scenarios
import CentralBank.Simulation (Scenario (..))

data Country
  = Ordinary
  | -- | Public debt is large, and the interest goes to the asset owners.
    ConcentratedWealth
  | -- | Public debt is large, and the interest goes to the workers.
    SharedWealth
  | -- | Firms borrowed too much in a boom.
    Overborrowed
  | -- | Resources will be short from the second to the third year.
    Undersupplied
  | -- | The government will insist on a balanced budget.
    Austere
  deriving (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving anyclass (NFData)

-- | The powers of the player (docs/DESIGN.md §5.6).
data Mandate
  = -- | Mode A.
    CentralBankOnly
  | -- | Mode B.
    CentralBankWithInfluence
  | -- | Mode C.
    WholeGovernment
  deriving (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving anyclass (NFData)

-- | An austere government cannot be chosen by a player who is the government.
countriesFor :: Mandate -> [Country]
countriesFor = \case
  CentralBankOnly -> [minBound .. maxBound]
  CentralBankWithInfluence -> [minBound .. maxBound]
  WholeGovernment -> filter (/= Austere) [minBound .. maxBound]

{- | Before the player takes office, a predecessor leaves everything unchanged for
this long. This gives the first meeting a past to judge from.
-}
predecessorYears :: Int
predecessorYears = 3

sandbox :: Country -> Mandate -> Volatility -> Regime -> Scenario
sandbox country mandate volatility regime =
  (empowered mandate situation)
    { volatility
    , regime
    , priorYears = predecessorYears
    }
  where
    situation = case country of
      Ordinary -> conventional
      ConcentratedWealth -> concentratedWealth
      SharedWealth -> sharedWealth
      Overborrowed -> fragile
      Undersupplied -> supplyCrunch
      Austere -> austere

-- | Let the country trade with the rest of the world.
trading :: Scenario -> Scenario
trading x = x{params = opened x.params}

-- | Let the people of a country behave as standard economics says, to the given degree.
following :: Doctrine -> Scenario -> Scenario
following doctrine x = x{params = q{doctrine}}
  where
    q = x.params

-- | Give the player the powers of a mandate. The government keeps its temperament.
empowered :: Mandate -> Scenario -> Scenario
empowered mandate x = x{authority}
  where
    authority = case mandate of
      WholeGovernment -> ConsolidatedGovernment
      CentralBankOnly -> IndependentGovernment temperament
      CentralBankWithInfluence -> PersuadableGovernment temperament
    temperament = case x.authority of
      ConsolidatedGovernment -> moderate
      IndependentGovernment mind -> mind
      PersuadableGovernment mind -> mind
      BargainingGovernment mind -> mind

-- | Let experience change the nature of a country (§5.20).
learning :: Scenario -> Scenario
learning x = x{learning = True}

-- | Let people spare a new government the blame for what it has inherited (§5.19).
welcoming :: Scenario -> Scenario
welcoming x = x{honeymoon = True}

-- | Let economists differ about the right policy rate (§5.19).
debating :: Scenario -> Scenario
debating x = x{debatable = True}

-- | Let people argue about the motives of the governor (§5.19).
gossipy :: Scenario -> Scenario
gossipy x = x{gossiping = True}

-- | Let workers join in waves of wage demands (§5.21), if incidents escalate at all.
organising :: Scenario -> Scenario
organising x = x{organised = True}

-- | Let a government that listens to the governor want something in return (§5.19).
bargaining :: Scenario -> Scenario
bargaining x = case x.authority of
  PersuadableGovernment mind -> x{authority = BargainingGovernment mind}
  _ -> x
