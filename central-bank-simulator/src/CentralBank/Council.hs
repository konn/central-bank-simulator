{-# LANGUAGE DeriveAnyClass #-}

{- | The council of the government and the central bank, in which both try to move each other
(docs/DESIGN.md §5.19).

The governor cannot be dismissed. So the government presses by other means: reappointment,
fiscal help, and what people think of the independence of the central bank.
-}
module CentralBank.Council
  ( -- * What governments demand
    Claim (..)
  , settingOf
  , obeying
  , demandOf
  , School (..)
  , bookRateOf
  , bookRate
  , Band (..)
  , bookBand
  , Demand (..)
  , compliance
  , excess

    -- * Relations
  , Relations (..)
  , strangers
  , rapportOf
  , approval
  , promise

    -- * Their course
  , Moment (..)
  , Turn (..)
  , proceed
  , budgetCouncil
  )
where

import Control.DeepSeq (NFData)
import Data.Maybe (isNothing, listToMaybe)
import GHC.Generics (Generic)

import CentralBank.Economy (stepsPerYear, timeStep)
import CentralBank.Economy.Dynamics (PolicyInput (..))
import CentralBank.Economy.Params
  ( inflationTarget
  , neutralRate
  , normalEmployment
  )
import CentralBank.Fiscal

data Claim
  = LowerRate
  | HigherRate
  | MoreBonds
  | FewerBonds
  | LooserBanks
  | StricterBanks
  | -- | Pay the banks less interest on their reserves.
    LeanerReserves
  deriving (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving anyclass (NFData)

-- | The setting that a claim is about.
settingOf :: Claim -> PolicyInput -> Double
settingOf = \case
  LowerRate -> (.policyRate)
  HigherRate -> (.policyRate)
  MoreBonds -> (.bondShareTarget)
  FewerBonds -> (.bondShareTarget)
  LooserBanks -> (.capitalRequirement)
  StricterBanks -> (.capitalRequirement)
  LeanerReserves -> (.reserveRemuneration)

-- | Meet a demand, unless the settings do so anyway.
obeying :: Demand -> PolicyInput -> PolicyInput
obeying d p = case d.claim of
  LowerRate -> p{policyRate = min d.level p.policyRate}
  HigherRate -> p{policyRate = max d.level p.policyRate}
  MoreBonds -> p{bondShareTarget = max d.level p.bondShareTarget}
  FewerBonds -> p{bondShareTarget = min d.level p.bondShareTarget}
  LooserBanks -> p{capitalRequirement = min d.level p.capitalRequirement}
  StricterBanks -> p{capitalRequirement = max d.level p.capitalRequirement}
  LeanerReserves -> p{reserveRemuneration = min d.level p.reserveRemuneration}

-- | Economists agree on the shape of the rule for the policy rate, but not on its weights.
data School
  = Balanced
  | JobsFirst
  | PricesFirst
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | The policy rate that a school recommends, given inflation and unemployment.
bookRateOf :: School -> Double -> Double -> Double
bookRateOf school inflation unemployment =
  neutralRate
    + onPrices * (inflation - inflationTarget)
    - onJobs * (unemployment - (1 - normalEmployment))
  where
    (onPrices, onJobs) = case school of
      Balanced -> (1.5, 1)
      JobsFirst -> (1.5, 2)
      PricesFirst -> (2, 0.5)

-- | What the most common textbook recommends.
bookRate :: Double -> Double -> Double
bookRate = bookRateOf Balanced

-- | The policy rates from the lowest to the highest that can be defended.
data Band = Band{lower, upper :: !Double}
  deriving (Show, Eq)

{- | Whatever any school recommends, given inflation and unemployment, and a little more,
because nobody can measure the neutral rate. If economists do not differ, only the
'bookRate' is left.
-}
bookBand
  :: Bool
  -- ^ Whether they differ.
  -> Double
  -> Double
  -> Band
bookBand differing inflation unemployment
  | differing =
      Band
        { lower = foldr (min . rate) book schools - doubt
        , upper = foldr (max . rate) book schools + doubt
        }
  | otherwise = Band{lower = book, upper = book}
  where
    book = bookRate inflation unemployment
    rate school = bookRateOf school inflation unemployment
    schools = [minBound .. maxBound]
    doubt = 0.005

{- | What a party wants most, and the level it asks for. It considers only half of what the
situation calls for, and before an election everybody but the austere wants a boom.
-}
demandOf
  :: Party
  -> Bool
  -- ^ Whether there is an election within a year.
  -> Double
  -- ^ The 'bookRate'.
  -> PolicyInput
  -> Maybe (Claim, Double)
demandOf party voting book now = listToMaybe (rate <> others)
  where
    ideal taste = neutralRate + 0.5 * (book - neutralRate) + taste
    boom = if voting then 0.01 else 0
    rate = case party of
      Centrists | voting -> cut (ideal (-boom))
      Centrists -> []
      Austerians -> rise (ideal 0.01)
      Builders -> cut (ideal (-0.02 - boom))
      TaxCutters -> cut (ideal (-0.015 - boom))
      Levellers -> cut (ideal (-0.015 - boom))
    others = case party of
      Centrists -> []
      Austerians -> atMost FewerBonds 0.2 0.04
      Builders -> atLeast MoreBonds 0.35 0.04
      TaxCutters -> atMost LooserBanks 0.08 0.01
      Levellers ->
        atMost LeanerReserves 0.5 0.2 <> atLeast StricterBanks 0.12 0.01
    cut goal =
      [ (LowerRate, quarters (max (-0.02) (max goal (now.policyRate - 0.02))))
      | now.policyRate - goal >= 0.01 - 1e-9
      , now.policyRate >= -0.01
      ]
    rise goal =
      [ (HigherRate, quarters (min goal (now.policyRate + 0.02)))
      | goal - now.policyRate >= 0.01 - 1e-9
      ]
    atMost claim level gap =
      [(claim, level) | settingOf claim now - level >= gap - 1e-9]
    atLeast claim level gap =
      [(claim, level) | level - settingOf claim now >= gap - 1e-9]
    quarters x = fromIntegral (round (400 * x) :: Int) / 400

data Demand = Demand
  { claim :: !Claim
  , before, level :: !Double
    -- ^ The setting when the demand was made, and the one asked for.
  , weight :: !Double
    -- ^ How much the government cares, from 0 to 1.
  , since, due :: !Int
    -- ^ In ticks since the player took office.
  , promised :: !Bool
  , instants :: !Int
    -- ^ How many instants have counted so far. Only the later half of the time does.
  , totalSetting, totalExcess :: !Double
    -- ^ Sums over these instants: the setting, and how far the policy rate went beyond
    -- the 'bookBand' in the direction asked for.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

-- | How far a setting meets a demand, from 0 to 1.
compliance :: Demand -> Double -> Double
compliance d setting =
  max 0 (min 1 ((setting - d.before) / (d.level - d.before)))

{- | How far the policy rate goes beyond the 'bookBand' in the direction of a claim. People
do not mind claims about the banks, nor what at least some economist can defend.
-}
excess :: Claim -> Band -> PolicyInput -> Double
excess claim band now = case claim of
  LowerRate -> band.lower - now.policyRate
  MoreBonds -> band.lower - now.policyRate
  HigherRate -> now.policyRate - band.upper
  FewerBonds -> now.policyRate - band.upper
  _ -> 0

data Relations = Relations
  { favour :: !Double
    -- ^ \(\Gamma\), from -1 to 1. Positive if the government owes the governor something.
  , independence :: !Double
    -- ^ \(q_{\mathrm{ind}}\): how far people believe that the central bank makes up its own
    -- mind, from 0 to 1.
  , demand :: !(Maybe Demand)
  , spurned :: !Bool
    -- ^ Whether the governor broke a promise to this government. It offers no more bargains.
  , grace :: !Double
    -- ^ How far people still spare the government the blame for the state of the
    -- country, from 0 to 1. It is new if this is 1.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

-- | Nobody owes anybody anything.
strangers :: Relations
strangers =
  Relations
    { favour = 0
    , independence = 1
    , demand = Nothing
    , spurned = False
    , grace = 0
    }

rapportOf :: Relations -> Rapport
rapportOf r =
  Rapport
    { credit = r.favour
    , pledged = maybe False (.promised) r.demand
    , repute = r.independence
    }

{- | How many people support the government, from 0 to 1, given the 'turnoverProbability'. A
new government is as popular as in good times, whatever it has inherited.
-}
approval :: Double -> Relations -> Double
approval risk r =
  0.65 * (1 - usualTurnover - (1 - r.grace) * (risk - usualTurnover))

-- | Promise to meet the demand that was made just now, if the government still listens.
promise :: Int -> Relations -> Relations
promise tick r = case r.demand of
  Just d
    | d.since == tick, not r.spurned -> r{demand = Just d{promised = True}}
  _ -> r

-- | What matters for the relations at one instant.
data Moment = Moment
  { tick :: !Int
  , party :: !Party
  , elected :: !Bool
    -- ^ Whether the party has just come to power.
  , honeymoon :: !Bool
    -- ^ Whether it is popular at first, whatever it has inherited.
  , voting :: !Bool
    -- ^ Whether there is an election within a year.
  , policy :: !PolicyInput
  , book :: !Double
    -- ^ The 'bookRate' according to the published statistics.
  , band :: !Band
    -- ^ The 'bookBand' according to them.
  , trust :: !Double
  , risk :: !Double
    -- ^ The 'turnoverProbability'.
  , conceded :: !Double
    -- ^ How much the government does at the request of the governor.
  }
  deriving (Show, Eq)

-- | What the newspapers may write about, the most striking first.
data Turn
  = Demanded !Claim
  | Complied !Claim
  | Defied !Claim
  | PromiseBroken
  | -- | The governor obeyed against all reason.
    Obeyed
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

-- | Let one time step pass.
proceed :: Moment -> Relations -> (Relations, [Turn])
proceed m old = (final, verdict <> [Demanded d.claim | Just d <- [fresh]])
  where
    drifted =
      old
        { favour =
            within
              (old.favour - timeStep * (0.5 * old.favour + 0.4 * m.conceded))
        , independence =
            old.independence + timeStep * (1 - old.independence) / 3
        , grace = old.grace * exp (-(timeStep / patience))
        }
    received
      | m.elected =
          -- A new government distrusts whoever served the last one.
          drifted
            { favour = -(0.3 * drifted.favour)
            , demand = Nothing
            , spurned = False
            , grace = if m.honeymoon then 1 else 0
            }
      | otherwise = drifted{demand = witness m <$> drifted.demand}
    (settled, verdict) = case received.demand of
      Just d | m.tick >= d.due -> settle m.trust d received{demand = Nothing}
      _ -> (received, [])
    fresh
      | isNothing settled.demand && (m.elected || budgetCouncil m.tick) =
          propose (approval m.risk settled) m
      | otherwise = Nothing
    final = maybe settled (\d -> settled{demand = Just d}) fresh

-- | How many years it takes until two thirds of the 'grace' are gone.
patience :: Double
patience = 0.75

within :: Double -> Double
within = max (-1) . min 1

-- | Whether the council meets before the next budget. Budgets are made at the turn of the
-- year, so this is the last regular meeting before that.
budgetCouncil :: Int -> Bool
budgetCouncil tick =
  tick > 0 && tick `mod` stepsPerYear == stepsPerYear - stepsPerYear `div` 8

-- | Given the support for the government.
propose :: Double -> Moment -> Maybe Demand
propose support m = do
  (claim, level) <- demandOf m.party m.voting m.book m.policy
  pure
    Demand
      { claim
      , before = settingOf claim m.policy
      , level
      , weight =
          max 0 (min 1 (support / 0.6)) * (if m.voting then 1 else 0.6)
      , since = m.tick
      , due =
          head' [t | t <- [m.tick + stepsPerYear `div` 2 ..], budgetCouncil t]
      , promised = False
      , instants = 0
      , totalSetting = 0
      , totalExcess = 0
      }
  where
    head' = foldr const m.tick

-- | Only the later half of the time counts, so that no gesture at the last moment helps.
witness :: Moment -> Demand -> Demand
witness m d
  | 2 * m.tick <= d.since + d.due = d
  | otherwise =
      d
        { instants = d.instants + 1
        , totalSetting = d.totalSetting + settingOf d.claim m.policy
        , totalExcess = d.totalExcess + excess d.claim m.band m.policy
        }

settle :: Double -> Demand -> Relations -> (Relations, [Turn])
settle trust d r =
  ( r
      { favour =
          within
            ( r.favour
                + 0.3
                  * d.weight
                  * (met - (1 - met) * (1 - 0.5 * standingOf trust))
                - (if broken then 0.3 else 0)
            )
      , independence =
          r.independence
            * (1 - 0.35 * met * clash)
            * (if broken then 0.85 else 1)
      , spurned = r.spurned || broken
      }
  , [PromiseBroken | broken]
      <> [Obeyed | met * clash >= 0.5]
      <> [if met >= 0.5 then Complied d.claim else Defied d.claim]
  )
  where
    average total = total / fromIntegral (max 1 d.instants)
    met = compliance d (average d.totalSetting)
    clash = max 0 (min 1 (average d.totalExcess / 0.02))
    broken = d.promised && met < 0.5
