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
  , burstRisk
  , landingChance
  , waveMomentum
  , Fate (..)
  , fates

    -- * What if
  , Alternative (..)
  , replays
  )
where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty

import CentralBank.Bubble (Fad, Stir (..), Turn (..), burstingRate, landingRate)
import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params (Params (..), normalWageShare)
import CentralBank.Economy.State (State (..))
import CentralBank.Game
  ( Game
  , Setup (..)
  , autopilot
  , observations
  , setup
  , stirs
  )
import CentralBank.Game qualified as Game (elapsed)
import CentralBank.Report (Report)
import CentralBank.Scenarios (ruleOfThumb)
import CentralBank.Simulation
import CentralBank.Survey (Observation (..), known)
import CentralBank.Wages (momentumOf)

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
    replay what =
      either
        (const [])
        id
        (autopilot (setup g) (strategyOf world what) (Game.elapsed g))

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

-- | The probability that a growing bubble bursts within a year, if nothing else changes.
burstRisk, landingChance :: Snapshot -> Maybe Double
burstRisk x =
  (\age -> 1 - exp (-(burstingRate age x))) <$> x.inputs.markets.frenzy
landingChance x =
  (\age -> 1 - exp (-(landingRate age x))) <$> x.inputs.markets.frenzy

-- | How strong a wave of wage demands is, from 0 to 1.
waveMomentum :: Snapshot -> Double
waveMomentum x = momentumOf x.inputs.disturbance

-- | What a fad came to.
data Fate
  = -- | There never was more to it.
    Harmless
  | -- | It could have become a bubble, and still can.
    Brewing
  | -- | It could have become a bubble, but the times were too bad.
    Withered
  | -- | A bubble since the given time.
    Growing !Double
  | -- | A bubble from the first time to the second.
    Bursted !Double !Double
  | -- | The same, but it ended without a crash.
    Landed !Double !Double
  deriving (Show, Eq)

-- | All fads with the time at which the newspapers first wrote about them, newest first.
fates :: Game -> [(Double, Fad, Fate)]
fates g =
  [ (t, x.fad, fate x)
  | (t, x) <- stirs g
  , x.turn `elem` [Passing, Sprouting]
  ]
  where
    fate x
      | x.turn == Passing = Harmless
      | Just began <- at Swelling =
          case (at Bursting, at Settling) of
            (Just ended, _) -> Bursted began ended
            (_, Just ended) -> Landed began ended
            _ -> Growing began
      | Just _ <- at Withering = Withered
      | otherwise = Brewing
      where
        at turn = lookup turn [(y.turn, t) | (t, y) <- stirs g, y.fad == x.fad]
