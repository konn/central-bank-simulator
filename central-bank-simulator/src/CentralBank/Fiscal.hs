{-# LANGUAGE DeriveAnyClass #-}

{- | Who decides fiscal policy, and how (docs/DESIGN.md §5.6, §5.10).

The economy only ever sees the resulting 'FiscalInput'.
-}
module CentralBank.Fiscal
  ( Authority (..)
  , Temperament (..)
  , moderate
  , fiscal

    -- * Its hidden state
  , Cabinet (..)
  , Office (..)
  , Shift (..)
  , installed
  , govern

    -- * Requests to the government
  , Appeal (..)
  , silent
  , persuasion
  , standingOf
  , Rapport (..)
  , unattached

    -- * Changes of government
  , Party (..)
  , Platform (..)
  , platformOf
  , turnoverProbability
  , usualTurnover
  , successors
  , electionWithinYear

    -- * The yearly budget of an independent government
  , reliefProbability
  , Relief (..)
  , ReliefKind (..)
  )
where

import Control.DeepSeq (NFData)
import Data.Functor.Identity (Identity)
import Data.MonadicStreamFunction (MSF, mealy)
import GHC.Generics (Generic)
import System.Random.SplitMix (SMGen, nextDouble)

import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params
import CentralBank.Economy.State (State (..))
import CentralBank.Keep (Keep)
import CentralBank.Random (Streams (..))

data Authority
  = -- | The government makes up its own mind; the player's fiscal wishes are ignored.
    IndependentGovernment !Temperament
  | -- | It listens to the requests of a trusted governor, but keeps its own mind.
    PersuadableGovernment !Temperament
  | -- | It listens as well, but wants something in return ("CentralBank.Council").
    BargainingGovernment !Temperament
  | -- | The player runs the central bank and the government as one.
    ConsolidatedGovernment
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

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
  , spendingGoal :: !(Maybe Double)
    -- ^ \(g_{\mathrm{goal}}\): where spending is headed, if anywhere.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

moderate :: Temperament
moderate =
  Temperament
    { austerity = 0
    , austerityBegins = 0
    , targetDeficit = 0.032
    , generosity = 1
    , cashPreference = 0.5
    , rescueZeal = 1
    , spendingGoal = Nothing
    }

-- | Who can run an independent government.
data Party
  = Centrists
  | -- | Spend less and raise taxes. Elected ones know a limit, unlike an incumbent with
    -- a deficit target.
    Austerians
  | -- | Spend more.
    Builders
  | -- | Cut taxes and support private investment.
    TaxCutters
  | -- | Tax incomes and investment, and pay benefits.
    Levellers
  deriving (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving anyclass (NFData, Keep)

-- | What a party does once it is in power.
data Platform = Platform
  { temperament :: !Temperament
  , taxShift :: !Double
    -- ^ Relative to the normal tax rate.
  , investmentPolicy :: !Double
    -- ^ See 'investmentSupport'.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

platformOf :: Party -> Platform
platformOf = \case
  Centrists ->
    Platform
      { temperament = moderate{spendingGoal = Just normalSpendingShare}
      , taxShift = 0
      , investmentPolicy = 0
      }
  Austerians ->
    Platform
      { temperament =
          moderate
            { spendingGoal = Just 0.19
            , generosity = 0.2
            , rescueZeal = 0.5
            }
      , taxShift = 0.01
      , investmentPolicy = 0
      }
  Builders ->
    Platform
      { temperament = moderate{spendingGoal = Just 0.215, generosity = 2}
      , taxShift = 0
      , investmentPolicy = 0.02
      }
  TaxCutters ->
    Platform
      { temperament = moderate{spendingGoal = Just 0.195, cashPreference = 0.1}
      , taxShift = -0.015
      , investmentPolicy = 0.03
      }
  Levellers ->
    Platform
      { temperament =
          moderate
            { spendingGoal = Just 0.215
            , generosity = 1.5
            , cashPreference = 1
            , rescueZeal = 0.5
            }
      , taxShift = 0.015
      , investmentPolicy = -0.02
      }

{- | Probability that the government falls in an election.

It rises with social unrest, unemployment and inflation (docs/DESIGN.md §5.6).
-}
turnoverProbability :: Snapshot -> Double
turnoverProbability x =
  min 0.9 $
    usualTurnover
      + 1.5 * unrest x
      + 2 * joblessness x
      + 2 * dearness x

-- | The probability in good times.
usualTurnover :: Double
usualTurnover = 0.08

{- | Who may come next, with their relative chances. Voters who lack work want the
state to spend, and voters who suffer from inflation want it to save.
-}
successors :: Party -> Snapshot -> [(Party, Double)]
successors current x =
  [(party, appeal party) | party <- [minBound .. maxBound], party /= current]
  where
    appeal = \case
      Centrists -> 1
      Austerians -> 1 + 50 * dearness x
      Builders -> 1 + 20 * joblessness x
      TaxCutters -> 1
      Levellers -> 1 + 10 * joblessness x

-- | Unemployment beyond the normal rate, and inflation beyond what voters tolerate.
joblessness, dearness :: Snapshot -> Double
joblessness x = max 0 (unemployment x - (1 - normalEmployment))
dearness x = max 0 (x.flow.inflation - 0.04)

data ReliefKind = CashPayment | TaxCut
  deriving (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving anyclass (NFData, Keep)

data Relief = Relief
  { kind :: !ReliefKind
  , size :: !Double
    -- ^ Annual cost relative to GDP.
  , expires :: !Double
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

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

{- | Turn what is known about the economy into fiscal policy, and tell who governs, and how
much it does because the governor asked for it.

The snapshot is the previous one: the government cannot react within an instant.
-}
fiscal
  :: Authority
  -> Double
  -- ^ Scales the probability of a change of government.
  -> Double
  -- ^ How firmly the government keeps its debt stable, see 'budgetRule'.
  -> Calibration
  -> Streams
  -> MSF
       Identity
       (Maybe Snapshot, FiscalInput, Appeal, Rapport)
       (FiscalInput, Maybe Party, Double)
fiscal authority turnover discipline cal =
  mealy (govern authority turnover discipline cal) . installed authority

-- | What a government remembers.
data Cabinet = Cabinet
  { office :: !Office
  , concessions :: !Shift
  }
  deriving (Show, Generic)
  deriving anyclass (Keep)

installed :: Authority -> Streams -> Cabinet
installed authority gens =
  Cabinet
    { office =
        Office
          { party = if mind.austerity > 0 then Austerians else Centrists
          , platform =
              Platform{temperament = mind, taxShift = 0, investmentPolicy = 0}
          , spending = normalSpendingShare
          , measures = []
          , debtTax = 0
          , budgetLuck = gens.budgetStream
          , votingLuck = gens.politicsStream
          , tick = 0
          }
    , concessions = Shift 0 0 0
    }
  where
    mind = case authority of
      IndependentGovernment x -> x
      PersuadableGovernment x -> x
      BargainingGovernment x -> x
      ConsolidatedGovernment -> moderate

-- | One step of 'fiscal'.
govern
  :: Authority
  -> Double
  -> Double
  -> Calibration
  -> (Maybe Snapshot, FiscalInput, Appeal, Rapport)
  -> Cabinet
  -> ((FiscalInput, Maybe Party, Double), Cabinet)
govern authority turnover discipline cal (seen, wishes, appeal, rapport) before =
  case authority of
    ConsolidatedGovernment -> ((wishes, Nothing, 0), before)
    IndependentGovernment _ -> ((alone, Just office.party, 0), before{office})
    PersuadableGovernment _ -> listening
    BargainingGovernment _ -> listening
  where
    (alone, office) = budgeting turnover discipline cal seen before.office
    own = alone{bankSupport = rescue rapport alone.bankSupport}
    shift = lobby (seen, own, appeal, rapport) before.concessions
    listening =
      ( ( own
            { spendingShare = own.spendingShare + shift.onSpending
            , taxRate = max 0 (own.taxRate + shift.onTaxes)
            , bankSupport = max 0 (own.bankSupport + shift.onBankSupport)
            }
        , Just office.party
        , conceded shift
        )
      , Cabinet{office, concessions = shift}
      )

-- | What a government does when nobody asks it for anything.
budgeting
  :: Double
  -> Double
  -> Calibration
  -> Maybe Snapshot
  -> Office
  -> (FiscalInput, Office)
budgeting turnover discipline cal latest office = case latest of
  Nothing ->
    (enact office, office{tick = office.tick + 1})
  Just seen -> (enact updated, updated)
    where
      updated = budgeted (elected (settled office))
      settled x =
        x
          { spending =
              x.spending
                + timeStep
                  * spendingDrift x.platform.temperament x.spending seen
          , measures = [m | m <- x.measures, m.expires > seen.time]
          , debtTax =
              x.debtTax
                + timeStep * (discipline * neededTax cal seen - x.debtTax)
          , tick = x.tick + 1
          }
      budgeted = if dayOfYear == 0 then budget seen else id
      elected = if isElectionDay then vote turnover seen else id
      -- Whoever governs when the player takes office was there before.
      isElectionDay =
        sinceFirstElection >= 0
          && sinceFirstElection `mod` (yearsBetweenElections * stepsPerYear)
            == 0
      sinceFirstElection =
        round ((seen.time + timeStep - firstElection) / timeStep) :: Int
      dayOfYear = office.tick `mod` stepsPerYear
  where
    enact now =
      FiscalInput
        { spendingShare = now.spending
        , taxRate =
            max
              0
              ( cal.normalTaxRate
                  + now.platform.taxShift
                  + now.debtTax
                  - total TaxCut
              )
        , workerRelief = 0.8 * total CashPayment
        , ownerRelief = 0.2 * total CashPayment
        , bankSupport = now.platform.temperament.rescueZeal
        , investmentSupport = now.platform.investmentPolicy
        , jobGuarantee = 0
        }
      where
        total k = sum [m.size | m <- now.measures, m.kind == k]

{- | The levels that the governor asks the government for. 'Nothing' leaves a matter to
the government.
-}
data Appeal = Appeal
  { askedSpending, askedTaxes :: !(Maybe Double)
  , askedBankSupport :: !(Maybe Double)
  , pledging :: !Bool
    -- ^ Promise to meet the demand of the government (§5.19), in return for its help.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

-- | Ask for nothing.
silent :: Appeal
silent = Appeal Nothing Nothing Nothing False

-- | What the relations with the government (§5.19) mean for fiscal policy and the economy.
data Rapport = Rapport
  { credit :: !Double
    -- ^ What the government owes the governor, from -1 to 1.
  , pledged :: !Bool
    -- ^ Whether the governor has promised to do what the government demands.
  , repute :: !Double
    -- ^ How independent people think the central bank is, from 0 to 1.
  , regard :: !Double
    -- ^ How much of the trust in the governor counts for the reappointment, from 0 to 1.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

-- | Governor and government leave each other alone.
unattached :: Rapport
unattached = Rapport{credit = 0, pledged = False, repute = 1, regard = 1}

-- | How far the government has moved from its own plans towards what is asked for.
data Shift = Shift{onSpending, onTaxes, onBankSupport :: !Double}
  deriving (Show, Generic)
  deriving anyclass (Keep)

{- | How much of a request the government grants in the end, given the overall trust in
the governor (§5.6) and their relations (§5.19).
-}
persuasion :: Rapport -> Double -> Double
persuasion rapport trust =
  min 0.9 $
    0.6 * max 0 (min 1 (standingOf trust + 0.4 * rapport.credit))
      + (if rapport.pledged then 0.3 else 0)

-- | The weight of the governor's word, from 0 to 1.
standingOf :: Double -> Double
standingOf trust = max 0 (min 1 ((trust - 0.4) / 0.4))

-- | How eager the government is to save banks, given how eager it is by itself.
rescue :: Rapport -> Double -> Double
rescue rapport zeal =
  max
    (if rapport.pledged then 1 else 0)
    (min (max 1 zeal) (zeal * (1 + 0.3 * rapport.credit)))

-- | How much the government has moved in total. One is a lot for a single matter.
conceded :: Shift -> Double
conceded x =
  sum
    [ min 1 (abs x.onSpending / 0.05)
    , min 1 (abs x.onTaxes / 0.05)
    , min 1 (abs x.onBankSupport)
    ]

{- | The government gives way by a part of the gap between its own plans and the level asked
for, in about half a year. An appeal that stands does not add up over time.
-}
lobby
  :: (Maybe Snapshot, FiscalInput, Appeal, Rapport) -> Shift -> Shift
lobby (seen, own, appeal, rapport) old = new
  where
    granted = maybe 0 (persuasion rapport . (.flow.trust)) seen
    towards limit before asked plan =
      before + 2 * timeStep * (granted * gap - before)
      where
        gap = maybe 0 (max (-limit) . min limit . subtract plan) asked
    new =
      Shift
        { onSpending =
            towards
              0.05
              old.onSpending
              appeal.askedSpending
              own.spendingShare
        , onTaxes = towards 0.05 old.onTaxes appeal.askedTaxes own.taxRate
        , onBankSupport =
            towards
              4
              old.onBankSupport
              appeal.askedBankSupport
              own.bankSupport
        }

data Office = Office
  { party :: !Party
  , platform :: !Platform
  , spending :: !Double
  , measures :: ![Relief]
  , debtTax :: !Double
    -- ^ What is added to the tax rate because of public debt.
  , budgetLuck, votingLuck :: !SMGen
  , tick :: !Int
  }
  deriving (Show, Generic)
  deriving anyclass (Keep)

-- | How much higher the tax rate has to be to bring public debt back to its usual level,
-- within political limits (§5.15).
neededTax :: Calibration -> Snapshot -> Double
neededTax cal seen =
  max (-0.05) (min 0.1 (0.08 * (ratio - cal.initialState.publicDebt)))
  where
    s = seen.state
    ratio =
      s.publicDebt
        / (s.priceLevel * s.productivity * s.labourForce * normalEmployment)

-- | In years since the player took office.
firstElection :: Double
firstElection = 1.5

yearsBetweenElections :: Int
yearsBetweenElections = 2

-- | Whether the voters are called within a year, but not right now.
electionWithinYear :: Double -> Bool
electionWithinYear now = next > now + 1e-9 && next <= now + 1 + 1e-9
  where
    next =
      firstElection
        + period
          * fromIntegral
            (max 0 (floor ((now - firstElection) / period + 1e-9) + 1 :: Int))
    period = fromIntegral yearsBetweenElections

{- | Decide whether the government stays in power. Always draws the same amount of
randomness. Relief that has been granted already stays in force.
-}
vote :: Double -> Snapshot -> Office -> Office
vote turnover seen office
  | luck < turnover * turnoverProbability seen =
      decided{party = winner, platform = platformOf winner}
  | otherwise = decided
  where
    (luck, g1) = nextDouble office.votingLuck
    (swing, g2) = nextDouble g1
    decided = office{votingLuck = g2}
    candidates = successors office.party seen
    winner = pick (swing * sum (map snd candidates)) candidates
    pick rest = \case
      (party, weight) : others
        | rest < weight || null others -> party
        | otherwise -> pick (rest - weight) others
      [] -> office.party

-- | Decide on relief. Always draws the same amount of randomness.
budget :: Snapshot -> Office -> Office
budget seen office
  | luck < reliefProbability mind seen =
      decided{measures = relief : office.measures}
  | otherwise = decided
  where
    (luck, g1) = nextDouble office.budgetLuck
    (taste, g2) = nextDouble g1
    (ambition, g3) = nextDouble g2
    decided = office{budgetLuck = g3}
    mind = office.platform.temperament
    size = 0.005 + 0.02 * ambition
    relief
      | taste < mind.cashPreference =
          Relief{kind = CashPayment, size, expires = seen.time + 1}
      | otherwise = Relief{kind = TaxCut, size, expires = seen.time + 2}

-- | Move spending towards the deficit target and the goal, within political limits.
spendingDrift :: Temperament -> Double -> Snapshot -> Double
spendingDrift mind spending seen
  | seen.time < mind.austerityBegins = 0
  | wanted < 0 = wanted * room (spending - 0.15)
  | otherwise = wanted * room (0.28 - spending)
  where
    wanted =
      maybe 0 (\goal -> 0.5 * (goal - spending)) mind.spendingGoal
        - mind.austerity
          * (seen.flow.deficit / seen.flow.nominalOutput - mind.targetDeficit)
    room distance = max 0 (min 1 (distance / 0.02))
