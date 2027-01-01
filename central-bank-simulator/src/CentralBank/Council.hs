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
  , wishOf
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

    -- * What people make of it
  , Rumour (..)
  , unsuspected
  , foreseen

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
import CentralBank.Keep (Keep)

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
  deriving anyclass (NFData, Keep)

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

{- | The policy rate that a party would like best. It considers only half of what the
situation calls for, and before an election everybody but the austere wants a boom.
-}
wishOf
  :: Party
  -> Bool
  -- ^ Whether there is an election within a year.
  -> Double
  -- ^ The 'bookRate'.
  -> Double
wishOf party voting book = neutralRate + 0.5 * (book - neutralRate) + taste
  where
    boom = if voting then 0.01 else 0
    taste = case party of
      Centrists -> -boom
      Austerians -> 0.01
      Builders -> -0.02 - boom
      TaxCutters -> -0.015 - boom
      Levellers -> -0.015 - boom

-- | What a party wants most, and the level it asks for.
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
    wish = wishOf party voting book
    rate = case party of
      Centrists | not voting -> []
      Austerians -> rise wish
      _ -> cut wish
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
  , rateBefore, gapBefore :: !Double
    -- ^ The policy rate when the demand was made, and how far it was above the 'bookRate'.
  , totalRate, totalGap, totalTilt :: !Double
    -- ^ Sums of the same, and of the 'tiltOf' the policy rate.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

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

-- | Where a government wants the policy rate to go, as a factor: 1 for down, -1 for up.
-- People take purchases of bonds for the same as a rate cut.
heading :: Claim -> Maybe Double
heading = \case
  LowerRate -> Just 1
  MoreBonds -> Just 1
  HigherRate -> Just (-1)
  FewerBonds -> Just (-1)
  _ -> Nothing

{- | Where a policy rate is in the band, seen from its middle in the given 'heading': 0 in the
middle or on the other side, and 1 at the end or beyond it.
-}
tiltOf :: Double -> Band -> Double -> Double
tiltOf way band rate = unit (way * (middle - rate) / max 0.005 half)
  where
    middle = (band.lower + band.upper) / 2
    half = (band.upper - band.lower) / 2

unit :: Double -> Double
unit = max 0 . min 1

{- | What people think about the motives of a governor whose policy can be defended. The same
policy may be flexible or obedient, and nobody can tell for sure. So opinions are divided,
and they waver.
-}
data Rumour = Rumour
  { obedience :: !Double
    -- ^ How much the governor has done for the government that is hard to explain otherwise,
    -- from -1 to 1. Positive if it wanted lower rates. People slowly forget it.
  , defiance :: !Double
    -- ^ How firmly the governor has refused a demand, from 0 to 1. They forget this, too.
  , hardship :: !Hardship
    -- ^ How bad things were when the governor last had to answer, or took office.
  , doubters :: !Double
    -- ^ How many people see obedience and not flexibility, from 0 to 1.
  , stake :: !Double
    -- ^ How much there is to talk about, from 0 to 1.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

-- | How much people suffer from high prices and from the lack of jobs, from 0 to 1.
data Hardship = Hardship{fromPrices, fromJobs :: !Double}
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

-- | Nobody has a reason to talk about the governor.
unsuspected :: Rumour
unsuspected =
  Rumour
    { obedience = 0
    , defiance = 0
    , hardship = Hardship 0 0
    , doubters = 0
    , stake = 0
    }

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
  , rumour :: !(Maybe Rumour)
    -- ^ 'Nothing' if people only mind policies that no economist would defend.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

-- | Nobody owes anybody anything.
strangers :: Relations
strangers =
  Relations
    { favour = 0
    , independence = 1
    , demand = Nothing
    , spurned = False
    , grace = 0
    , rumour = Nothing
    }

rapportOf :: Relations -> Rapport
rapportOf r =
  Rapport
    { credit = r.favour
    , pledged = maybe False (.promised) r.demand
    , repute = r.independence
    , regard = maybe 1 (const (1 - 0.4 * (1 - r.independence))) r.rumour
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
  , inflation, unemployment :: !Double
    -- ^ According to the published statistics.
  , mood :: !Double
    -- ^ How suspicious people happen to be. It wavers around zero.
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
  deriving anyclass (NFData, Keep)

-- | Let one time step pass.
proceed :: Moment -> Relations -> (Relations, [Turn])
proceed m before = (final, verdict <> [Demanded d.claim | Just d <- [fresh]])
  where
    old = maybe before (\x -> gossip m before x) before.rumour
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
      Just d | m.tick >= d.due -> settle m d received{demand = Nothing}
      _ -> (received, [])
    fresh
      | isNothing settled.demand && (m.elected || budgetCouncil m.tick) =
          propose (approval m.risk settled) m
      | otherwise = Nothing
    final = maybe settled (\d -> settled{demand = Just d}) fresh

{- | People talk about the motives of the governor for one time step, and the independence
suffers as far as they agree that it was obedience.

They look at three things: what the governor did when the government demanded something,
whether the policy rate stays where the government wants it even without a demand, and
whether things have become worse since.
-}
gossip :: Moment -> Relations -> Rumour -> Relations
gossip m r x =
  r
    { independence =
        r.independence
          * ( 1
                - timeStep
                  * 0.9
                  * lenience 0.4 (approval m.risk r)
                  * stake
                  * unit ((doubters - 0.3) / 0.7)
            )
    , rumour =
        Just
          x
            { obedience = x.obedience * fading 2
            , defiance = x.defiance * fading 3
            , hardship = if m.tick <= 1 then hardshipOf m else x.hardship
            , doubters
            , stake
            }
    }
  where
    fading years = exp (-(timeStep / years))
    -- Who is refusing something right now need not wait for the verdict.
    firmness = case r.demand of
      Just d
        | Just _ <- heading d.claim ->
            max x.defiance (1 - compliance d (settingOf d.claim m.policy))
      _ -> x.defiance
    (stake, way) = max (abs x.obedience, signum x.obedience) (tacit, wanted)
    wish = wishOf m.party m.voting m.book
    wanted
      | abs (wish - m.book) < 0.005 = 0
      | otherwise = signum (m.book - wish)
    -- Nobody blames a governor at once for what the predecessor has left.
    settledIn = unit (fromIntegral m.tick / fromIntegral (2 * stepsPerYear))
    tacit =
      0.6
        * settledIn
        * (1 - firmness)
        * max 0.2 (worsening wanted)
        * tiltOf wanted m.band m.policy.policyRate
    worsening direction
      | direction > 0 = since (.fromPrices)
      | direction < 0 = since (.fromJobs)
      | otherwise = 0
    since f = max 0 (f (hardshipOf m) - f x.hardship / 2)
    doubters =
      1
        / ( 1
              + exp
                ( 1.5
                    - 2.5 * stake
                    - 3 * worsening way
                    + 1.5 * firmness
                    + 2 * (m.trust - 0.6)
                    - 1.2 * m.mood
                )
          )

hardshipOf :: Moment -> Hardship
hardshipOf m =
  Hardship
    { fromPrices = unit ((m.inflation - inflationTarget - 0.01) / 0.04)
    , fromJobs = unit ((m.unemployment - (1 - normalEmployment) - 0.02) / 0.06)
    }

-- | To follow a popular government looks less like obedience. Given by how much at most, and
-- the support for the government.
lenience :: Double -> Double -> Double
lenience most support = 1 - most * unit ((support - 0.2) / 0.4)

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
      , rateBefore = m.policy.policyRate
      , gapBefore = m.policy.policyRate - m.book
      , totalRate = 0
      , totalGap = 0
      , totalTilt = 0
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
        , totalRate = d.totalRate + m.policy.policyRate
        , totalGap = d.totalGap + m.policy.policyRate - m.book
        , totalTilt =
            d.totalTilt
              + maybe
                0
                (\way -> tiltOf way m.band m.policy.policyRate)
                (heading d.claim)
        }

settle :: Moment -> Demand -> Relations -> (Relations, [Turn])
settle m d r =
  ( r
      { favour =
          within
            ( r.favour
                + 0.3
                  * d.weight
                  * (met - (1 - met) * (1 - 0.5 * standingOf m.trust))
                - (if broken then 0.3 else 0)
            )
      , independence =
          r.independence
            * (1 - 0.35 * mercy * met * clash)
            * (if broken then 0.85 else 1)
      , spurned = r.spurned || broken
      , rumour = remembered <$> r.rumour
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
    -- What no economist defends is hardly excused by the voters.
    mercy
      | isNothing r.rumour = 1
      | otherwise = lenience 0.15 (approval m.risk r)
    remembered x = case heading d.claim of
      Nothing -> x
      Just way ->
        x
          { obedience =
              if abs x.obedience > met * oddity way
                then x.obedience
                else way * met * oddity way
          , defiance = 1 - met
          , hardship = hardshipOf m
          }
    oddity way =
      oddityOf
        way
        (average d.totalTilt)
        (d.gapBefore - average d.totalGap)
        (d.rateBefore - average d.totalRate)

{- | How hard it is to explain a policy otherwise than by the wishes of the government. It
looks odd to go to the end of the band, and more so to swerve there although the statistics
do not call for it.
-}
oddityOf
  :: Double
  -- ^ The 'heading'.
  -> Double
  -- ^ The 'tiltOf' the policy rate.
  -> Double
  -- ^ How far the policy rate has come down, compared with the 'bookRate'.
  -> Double
  -- ^ And by itself.
  -> Double
oddityOf way tilt gapShift rateShift =
  unit (0.15 + tilt * (0.35 + 0.5 * swerve))
  where
    swerve = unit (min (way * gapShift) (way * rateShift) / 0.02)

{- | How odd it would look to keep a policy that meets a demand, if the statistics stayed as
they are. 'Nothing' for demands that nobody talks about.
-}
foreseen :: Band -> Double -> Demand -> PolicyInput -> Maybe Double
foreseen band book d policy = do
  way <- heading d.claim
  pure
    ( oddityOf
        way
        (tiltOf way band policy.policyRate)
        (d.gapBefore - (policy.policyRate - book))
        (d.rateBefore - policy.policyRate)
    )
