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

    -- * The hidden state
  , Nation (..)
  , settle
  , evolve

    -- * Experiments
  , incidentsOf
  , play
  )
where

import Control.Arrow (arr, (>>>))
import Control.DeepSeq (NFData)
import Data.Functor.Identity (Identity)
import Data.Maybe (isJust)
import Data.MonadicStreamFunction (MSF, mealy)
import GHC.Generics (Generic)

import CentralBank.Bubble
import CentralBank.Disturbance
import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params
import CentralBank.Economy.State (State (..))
import CentralBank.Fiscal
import CentralBank.Foresight (Forum, consult, convened)
import CentralBank.Habits (Experience, inexperienced, live)
import CentralBank.Keep (Keep)
import CentralBank.Markets (Trading, appraise, opening)
import CentralBank.Random
import CentralBank.Wages (Movement, Stage, content, rally)
import CentralBank.Wages qualified as Wages (Wave (..))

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
  deriving anyclass (NFData, Keep)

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
  deriving anyclass (NFData, Keep)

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
  , struck :: ![Incident]
    -- ^ What has happened since the instant before.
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
negotiate scenario seed = run <$> calibrate scenario.params
  where
    run cal = mealy (evolve scenario cal) (settle scenario seed cal)

{- | Everything that matters for the future of a country, apart from what its 'Scenario'
says. Each part is the hidden state of one of the modules.
-}
data Nation = Nation
  { clock :: !Int
    -- ^ The tick that comes next. Zero is when the player takes office.
  , cabinet :: !Cabinet
  , fever :: !Fever
  , movement :: !Movement
  , forum :: !Forum
  , noise :: !Noise
  , chronicle :: !Chronicle
  , trading :: !Trading
  , experience :: !Experience
  , progress :: !Progress
  }
  deriving (Show)

-- | The country before the first instant.
settle :: Scenario -> Seed -> Calibration -> Nation
settle scenario seed cal =
  Nation
    { clock = first
    , cabinet = installed scenario.authority gens
    , fever = sober gens
    , movement = content gens.wageStream
    , forum = convened gens.beliefStream
    , noise = hushed gens
    , chronicle =
        unwritten
          (scenario.params.openness > 0)
          scenario.volatility
          scenario.incidents
          (fromIntegral (-scenario.priorYears))
          gens.incidentStream
    , trading = opening gens.tradingStream
    , experience = inexperienced
    , progress =
        founded first cal.initialState{confidence = scenario.initialConfidence}
    }
  where
    first = -scenario.priorYears * stepsPerYear
    gens = streams seed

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

-- | Let one time step pass.
evolve
  :: Scenario
  -> Calibration
  -> (Action, Rapport)
  -> Nation
  -> (World, Nation)
evolve scenario cal (action, rapport) before =
  ( World
      { outcome
      , rulers
      , stirs = bubbly.stirs
      , rallies = wave.stages
      , favours
      , struck
      }
  , Nation
      { clock = before.clock + 1
      , cabinet
      , fever
      , movement
      , forum
      , noise
      , chronicle
      , trading
      , experience
      , progress
      }
  )
  where
    now = fromIntegral before.clock * timeStep
    q = scenario.params
    -- Everybody reacts to what there was just before.
    seen = case before.progress of
      Alive _ _ _ previous -> previous
      Dead _ x -> Just x
    ((decided, rulers, favours), cabinet) =
      govern
        scenario.authority
        scenario.volatility.politicalTurnover
        q.doctrine.budgetRule
        cal
        (seen, action.wishes, action.appeal, rapport)
        before.cabinet
    (bubbly, fever) =
      swell timeStep scenario.volatility (now, seen) before.fever
    (wave, movement) =
      rally
        timeStep
        ( if scenario.organised
            then scenario.volatility
            else scenario.volatility{wavesPerYear = 0}
        )
        (now, seen, isJust bubbly.frenzy)
        before.movement
    (outlook, forum) = consult q seen before.forum
    (struck, chronicle) =
      turnPage (q.openness > 0) scenario.volatility now before.chronicle
    (usual, noise) =
      disturb
        timeStep
        scenario.volatility
        scenario.shocks
        chronicle.happened
        now
        before.noise
    (markets, trading) =
      appraise
        timeStep
        scenario.volatility.shareTrading
        (seen, usual.marketMood, bubbly.frenzy, bubbly.waning)
        before.trading
    (habits, experience)
      | scenario.learning = live q (now, seen) before.experience
      | otherwise = (unshaped, before.experience)
    (outcome, progress) =
      carryOn
        scenario.regime
        q
        cal
        Inputs
          { policy = action.policy
          , fiscal = decided
          , disturbance = together (together usual bubbly.effect) wave.effect
          , outlook
          , markets
          , independence = rapport.repute
          , habits
          }
        before.progress

latest :: Outcome -> Snapshot
latest (Running x) = x
latest (Collapsed _ x) = x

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
  let go :: Maybe Snapshot -> Nation -> [Outcome]
      go seen nation = world.outcome : go (Just (latest world.outcome)) after
        where
          now = fromIntegral nation.clock * timeStep
          (world, after) =
            evolve scenario cal (strategy cal now seen, unattached) nation
      ticks = round (years * fromIntegral stepsPerYear) + 1
  pure (untilCollapse (take ticks (go Nothing (settle scenario seed cal))))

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
