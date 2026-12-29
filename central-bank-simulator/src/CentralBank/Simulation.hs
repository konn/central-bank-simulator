{-# LANGUAGE Arrows #-}
{-# LANGUAGE DeriveAnyClass #-}

-- | A whole game: the economy, the government, the world, and the player's decisions.
module CentralBank.Simulation
  ( Scenario (..)
  , baselineScenario
  , Blunder (..)
  , Action (..)
  , Appeal (..)
  , silent
  , Strategy
  , steady
  , predecessor
  , succeeding
  , rateSchedule
  , World (..)
  , simulate
  , negotiate
  , incidentsOf
  , play
  )
where

import Control.Arrow (arr, returnA, (>>>))
import Control.DeepSeq (NFData)
import Data.Functor.Identity (Identity (..))
import Data.Maybe (isJust)
import Data.MonadicStreamFunction (MSF, embed, feedback, mealy)
import GHC.Generics (Generic)

import CentralBank.Bubble
import CentralBank.Disturbance
import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params
import CentralBank.Economy.State (State (..))
import CentralBank.Fiscal
import CentralBank.Foresight (foresee)
import CentralBank.Habits (accustom)
import CentralBank.Markets (appraise)
import CentralBank.Random
import CentralBank.Wages (Stage, wave)
import CentralBank.Wages qualified as Wages

data Scenario = Scenario
  { params :: !Params
  , authority :: !Authority
  , regime :: !Regime
  , volatility :: !Volatility
  , shocks :: ![SupplyShock]
  , incidents :: ![Incident]
    -- ^ Certain to happen, in chronological order. Random ones come on top.
  , priorYears :: !Int
    -- ^ How long the simulation runs before time zero, when the player takes office.
  , initialConfidence :: !Double
  , blunder :: !(Maybe Blunder)
    -- ^ What the predecessor did, other than leaving everything as it was.
  , learning :: !Bool
    -- ^ Whether experience changes the nature of the country (§5.20).
  , honeymoon :: !Bool
    -- ^ Whether a new government is popular at first, whatever it has inherited (§5.19).
  , debatable :: !Bool
    -- ^ Whether economists differ about the right policy rate, so that the governor has some
    -- latitude before looking obedient (§5.19).
  , gossiping :: !Bool
    -- ^ Whether people argue about the motives of the governor within that latitude (§5.19).
  , organised :: !Bool
    -- ^ Whether workers may begin a wave of wage demands (§5.21).
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

-- | A lasting mistake of the predecessor (docs/DESIGN.md §8.2).
data Blunder = Blunder
  { since :: !Double
    -- ^ In years before the player takes office, so it is negative.
  , rate :: !Double
    -- ^ The policy rate from then on.
  , spending :: !Double
    -- ^ Public spending, if the office comes with the powers of the government.
  , intervention :: !Double
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

baselineScenario :: Scenario
baselineScenario =
  Scenario
    { params = baseline
    , authority = IndependentGovernment moderate
    , regime = Overthrowable
    , volatility = ordinary
    , shocks = []
    , incidents = []
    , priorYears = 0
    , initialConfidence = 0
    , blunder = Nothing
    , learning = False
    , honeymoon = False
    , debatable = False
    , gossiping = False
    , organised = False
    }

-- | What the player sets at each instant.
data Action = Action
  { policy :: !PolicyInput
  , wishes :: !FiscalInput
    -- ^ Only a 'ConsolidatedGovernment' listens to these.
  , appeal :: !Appeal
    -- ^ Only a 'PersuadableGovernment' listens to this.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

-- | What there is to know at one instant.
data World = World
  { outcome :: !Outcome
  , rulers :: !(Maybe Party)
    -- ^ 'Nothing' if the player is the government.
  , stirs :: ![Stir]
    -- ^ What became of fads and bubbles at this instant.
  , rallies :: ![Stage]
    -- ^ How far a wave of wage demands has come at this instant.
  , favours :: !Double
    -- ^ How much the government does because the governor asked for it.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

{- | The game as a signal function from the player's decisions to the true state.

A scenario, a seed, and a sequence of actions determine the run completely.
-}
simulate
  :: Scenario -> Seed -> Either CalibrationError (MSF Identity Action World)
simulate scenario seed = (arr (,unattached) >>>) <$> negotiate scenario seed

-- | The same, if the relations between governor and government matter.
negotiate
  :: Scenario
  -> Seed
  -> Either CalibrationError (MSF Identity (Action, Rapport) World)
negotiate scenario seed = game scenario seed <$> calibrate scenario.params

{- | Everything that will happen in a run, in chronological order. May be endless.
Bubbles and waves of wage demands are not among it, because they depend on the player.

The predecessor would do nothing about a run on the banks, and could leave a ruined
country behind. So there are no rumours about banks before the player takes office.
-}
incidentsOf :: Scenario -> Seed -> [Incident]
incidentsOf scenario seed = merge scenario.incidents surprises
  where
    surprises =
      filter (\x -> x.kind /= BankRumour || x.begins >= 0) $
        randomIncidents
          (scenario.params.openness > 0)
          scenario.volatility
          (fromIntegral (-scenario.priorYears))
          (streams seed).incidentStream
    merge (x : xs) (y : ys)
      | x.begins <= y.begins = x : merge xs (y : ys)
      | otherwise = y : merge (x : xs) ys
    merge xs ys = xs <> ys

game
  :: Scenario
  -> Seed
  -> Calibration
  -> MSF Identity (Action, Rapport) World
game scenario seed cal = feedback Nothing $ proc ((action, rapport), seen) -> do
  now <- clock first -< ()
  (decided, rulers, favours) <-
    fiscal
      scenario.authority
      scenario.volatility.politicalTurnover
      scenario.params.doctrine.budgetRule
      cal
      gens
      -<
        (seen, action.wishes, action.appeal, rapport)
  bubbly <- bubble timeStep scenario.volatility gens -< (now, seen)
  rally <-
    wave
      timeStep
      ( if scenario.organised
          then scenario.volatility
          else scenario.volatility{wavesPerYear = 0}
      )
      gens.wageStream
      -<
        (now, seen, isJust bubbly.frenzy)
  outlook <- foresee scenario.params gens.beliefStream -< seen
  usual <-
    disturbances
      timeStep
      scenario.volatility
      scenario.shocks
      (incidentsOf scenario seed)
      gens
      -<
        now
  markets <-
    appraise timeStep scenario.volatility.shareTrading gens.tradingStream
      -<
        (seen, usual.marketMood, bubbly.frenzy, bubbly.waning)
  habits <- remembered -< (now, seen)
  outcome <-
    economy scenario.regime scenario.params cal first start
      -<
        Inputs
          { policy = action.policy
          , fiscal = decided
          , disturbance = together (together usual bubbly.effect) rally.effect
          , outlook
          , markets
          , independence = rapport.repute
          , habits
          }
  returnA
    -<
      ( World
          { outcome
          , rulers
          , stirs = bubbly.stirs
          , rallies = rally.stages
          , favours
          }
      , Just (latest outcome)
      )
  where
    first = -scenario.priorYears * stepsPerYear
    remembered
      | scenario.learning = accustom scenario.params
      | otherwise = pure unshaped
    gens = streams seed
    start = cal.initialState{confidence = scenario.initialConfidence}

latest :: Outcome -> Snapshot
latest (Running x) = x
latest (Collapsed _ x) = x

clock :: Int -> MSF Identity () Double
clock = mealy (\() n -> (fromIntegral n * timeStep, n + 1))

{- | How a simulated player decides, given the time and the latest snapshot.

This sees the true state, so it is for experiments and tests only.
-}
type Strategy = Calibration -> Double -> Maybe Snapshot -> Action

-- | Keep every instrument at its neutral setting.
steady :: Strategy
steady cal _ _ =
  Action{policy = neutralPolicy, wishes = neutralFiscal cal, appeal = silent}

-- | What the predecessor of the player does in office, and would go on doing.
predecessor :: Scenario -> Strategy
predecessor scenario cal now seen = case scenario.blunder of
  Just x
    | now >= x.since - 1e-9 ->
        Action
          { policy =
              usual.policy{policyRate = x.rate, intervention = x.intervention}
          , wishes = usual.wishes{spendingShare = x.spending}
          , appeal = silent
          }
  _ -> usual
  where
    usual = steady cal now seen

{- | Let a strategy take over from the predecessor. Its first decision applies after time
zero, like that of the player.
-}
succeeding :: Scenario -> Strategy -> Strategy
succeeding scenario successor cal now
  | now <= 1e-9 = predecessor scenario cal now
  | otherwise = successor cal now

-- | Run a strategy for some years from the first instant, or until the economy collapses.
play
  :: Scenario -> Seed -> Strategy -> Double -> Either CalibrationError [Outcome]
play scenario seed strategy years = do
  cal <- calibrate scenario.params
  let loop = feedback Nothing $ proc ((), seen) -> do
        now <- clock (-scenario.priorYears * stepsPerYear) -< ()
        world <- game scenario seed cal -< (strategy cal now seen, unattached)
        returnA -< (world.outcome, Just (latest world.outcome))
      ticks = round (years * fromIntegral stepsPerYear) + 1
  pure (untilCollapse (runIdentity (embed loop (replicate ticks ()))))

untilCollapse :: [Outcome] -> [Outcome]
untilCollapse =
  foldr (\x rest -> case x of Running _ -> x : rest; Collapsed _ _ -> [x]) []

-- | Follow a schedule for the policy rate and leave everything else neutral.
rateSchedule :: (Double -> Double) -> Strategy
rateSchedule rate cal now _ =
  Action
    { policy =
        neutralPolicy{policyRate = rate now}
    , wishes = neutralFiscal cal
    , appeal = silent
    }
