{- | What really happened: the only access to hidden values (docs/DESIGN.md §8.3).

The user interface may use this module only in spoiler mode.
-}
module CentralBank.Hindsight
  ( Hindsight
  , lookBack
  , game
  , truth
  , atFirstSight

    -- * Explanations
  , PriceForces (..)
  , priceForces
  , Balances (..)
  , balances

    -- * What if
  , Alternative (..)
  , replays
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty

import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params (Params (..), normalWageShare)
import CentralBank.Economy.State (State (..))
import CentralBank.Game (Game, Setup (..), observations, setup)
import CentralBank.Report (Report)
import CentralBank.Scenarios (ruleOfThumb)
import CentralBank.Simulation
import CentralBank.Survey (Observation (..), known)

-- | Everything about the course of a game so far. Lists start with the newest.
data Hindsight = Hindsight
  { game :: !Game
  , truth :: !(NonEmpty Snapshot)
  , atFirstSight :: !(NonEmpty Report)
    -- ^ What the player was shown at each moment, before later revisions.
  , replays :: ![(Alternative, [Outcome])]
    -- ^ In chronological order. Computed on demand.
  }

-- | Everything else follows from the game.
instance Eq Hindsight where
  a == b = a.game == b.game

game :: Hindsight -> Game
game h = h.game

truth :: Hindsight -> NonEmpty Snapshot
truth h = h.truth

atFirstSight :: Hindsight -> NonEmpty Report
atFirstSight h = h.atFirstSight

replays :: Hindsight -> [(Alternative, [Outcome])]
replays h = h.replays

lookBack :: Game -> Hindsight
lookBack g =
  Hindsight
    { game = g
    , truth = fmap (.snapshot) seen
    , atFirstSight =
        fmap
          (NonEmpty.head . known (setup g).precision)
          (suffixes seen)
    , replays = [(what, replay what) | what <- [minBound .. maxBound]]
    }
  where
    seen = observations g
    suffixes xs@(_ :| rest) =
      xs :| maybe [] (NonEmpty.toList . suffixes) (NonEmpty.nonEmpty rest)
    world = (setup g).scenario
    elapsed = (NonEmpty.head seen).snapshot.time + fromIntegral world.priorYears
    replay what =
      either
        (const [])
        id
        ( play
            world
            (setup g).seed
            (succeeding world (strategyOf world what))
            elapsed
        )

-- | Another way to govern the same country, through the same events.
data Alternative
  = -- | Go on like the predecessor.
    Unchanged
  | -- | Follow expected inflation and jobs, and lend to banks in need.
    ByTheBook
  deriving (Show, Eq, Ord, Enum, Bounded)

strategyOf :: Scenario -> Alternative -> Strategy
strategyOf world = \case
  Unchanged -> predecessor world
  ByTheBook -> ruleOfThumb

-- | The terms that add up to inflation (§5.3).
data PriceForces = PriceForces
  { expectations :: !Double
  , costs :: !Double
    -- ^ Wages and resources, compared with the usual share of wages.
  , imports :: !Double
    -- ^ The exchange rate, through the prices of imports.
  , shortages :: !Double
    -- ^ Demand beyond the capacity.
  , chance :: !Double
  }
  deriving (Show, Eq)

priceForces :: Params -> Snapshot -> PriceForces
priceForces q x =
  PriceForces
    { expectations = x.state.expectedInflation
    , costs =
        log
          ( x.flow.wageShare
              / normalWageShare
              * (1 + x.inputs.disturbance.costPush)
          )
    , imports = q.openness * log x.flow.realExchangeRate
    , shortages = 0.5 * max 0 (x.flow.realDemand / x.flow.realCapacity - 1)
    , chance = x.inputs.disturbance.pricingNoise
    }

{- | Net lending by sector relative to GDP (§3.4). What the government borrows is what
the others save together.
-}
data Balances = Balances
  { governmentDeficit, workers, owners, firms, banks, foreigners :: !Double
  }
  deriving (Show, Eq)

balances :: Snapshot -> Balances
balances x =
  Balances
    { governmentDeficit = share f.debtIssue
    , workers = share (f.workerNetIncome - p * f.workerConsumption)
    , owners = share (f.ownerNetIncome - p * f.ownerConsumption)
    , firms =
        share
          ( f.firmProfit
              + f.investmentGrants
              - f.firmDividend
              - p * f.realInvestment
          )
    , banks =
        share (f.bankProfit + f.defaults - f.bankDividend + f.capitalInjection)
    , foreigners = share (-f.currentAccount)
    }
  where
    f = x.flow
    p = x.state.priceLevel
    share amount = amount / f.nominalOutput
