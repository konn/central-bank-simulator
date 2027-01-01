{-# LANGUAGE DeriveAnyClass #-}

{- | People who look ahead (docs/DESIGN.md §5.16).

Three forecasters compute the next years with the same small model, but believe different
things. People listen most to those who were right lately. Nobody knows what will happen:
the forecasters see only the past and the present, and in quiet times they all expect the
usual.
-}
module CentralBank.Foresight
  ( foresee

    -- * Its hidden state
  , Forum (..)
  , Forecast (..)
  , convened
  , consult

    -- * Forecasting
  , School (..)
  , Beliefs (..)
  , beliefsOf
  , Sight (..)
  , usualSight
  , opinionOf
  , audiences
  )
where

import Data.Functor.Identity (Identity)
import Data.List (unfoldr)
import Data.MonadicStreamFunction (MSF, mealy)
import GHC.Generics (Generic)
import System.Random.SplitMix (SMGen, nextDouble, splitSMGen)

import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params
import CentralBank.Economy.State (State (..))
import CentralBank.Keep (Keep)

data School
  = -- | Whatever happened lately goes on.
    Record
  | -- | The central bank keeps its promise, as far as it is trusted.
    Promise
  | -- | Public debt ends in inflation.
    Debt
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | What a forecaster believes about the economy, for good.
data Beliefs = Beliefs
  { recovery :: !Double
    -- ^ How fast demand returns to normal by itself, per year.
  , rateEffect :: !Double
    -- ^ How much a real interest rate above the usual one lowers demand, per year.
  , priceSlope :: !Double
    -- ^ How much demand above normal raises inflation, per year.
  , pull :: !Double
    -- ^ How fast inflation returns to its anchor, per year.
  , trusting :: !Bool
    -- ^ Whether that takes trust in the central bank.
  , debtFear :: !Double
    -- ^ How much inflation comes from additional public debt of a year's output.
  , reaction :: !Double
    -- ^ How strongly the central bank reacts to inflation. Zero if it leaves the rate as
    -- it is.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (Keep)

-- | Schools differ in kind, and every world has its own variant of each.
beliefsOf :: SMGen -> School -> Beliefs
beliefsOf gen school = case school of
  Record ->
    common
      { rateEffect = 0
      , priceSlope = 0
      , pull = 0
      , trusting = False
      , debtFear = 0
      , reaction = 0
      }
  Promise ->
    common
      { pull = 5 `from` (1.5, 3)
      , trusting = True
      , debtFear = 0
      , reaction = 1.5
      }
  Debt ->
    common{trusting = False, debtFear = 4 `from` (0.03, 0.07), reaction = 0.7}
  where
    common =
      Beliefs
        { recovery = 0 `from` (0.4, 0.8)
        , rateEffect = 1 `from` (0.2, 0.6)
        , priceSlope = 2 `from` (0.05, 0.2)
        , pull = 3 `from` (0.6, 1.2)
        , trusting = False
        , debtFear = 0
        , reaction = 0
        }
    dice =
      unfoldr (Just . nextDouble) (generators !! fromEnum school)
    generators = unfoldr (Just . splitSMGen) gen
    from :: Int -> (Double, Double) -> Double
    n `from` (lo, hi) = lo + (hi - lo) * dice !! n

-- | What everybody can see today.
data Sight = Sight
  { recentInflation, currentGap, currentRate :: !Double
  , additionalDebt :: !Double
    -- ^ Beyond the usual, relative to normal output.
  , additionalBorrowing :: !Double
    -- ^ How fast that grows, per year.
  , trustInPrices :: !Double
  }
  deriving (Show, Eq)

usualSight :: Sight
usualSight =
  Sight
    { recentInflation = inflationTarget
    , currentGap = 0
    , currentRate = neutralRate
    , additionalDebt = 0
    , additionalBorrowing = 0
    , trustInPrices = 1
    }

data Moment = Moment{inflation, gap, rate, debt :: !Double}

-- | The next three years, by quarters.
forecast :: Params -> Beliefs -> Sight -> [Moment]
forecast q b now = take 12 (drop 1 (iterate advance today))
  where
    today =
      Moment
        { inflation = now.recentInflation
        , gap = now.currentGap
        , rate = now.currentRate
        , debt = now.additionalDebt
        }
    pull = b.pull * (if b.trusting then now.trustInPrices else 1)
    advance x =
      Moment
        { inflation =
            within (-0.1) 0.4 $
              x.inflation
                + quarter
                  * (b.priceSlope * x.gap + pull * (anchor - x.inflation))
        , gap =
            within (-0.15) 0.15 $
              x.gap - quarter * (b.recovery * x.gap + b.rateEffect * dearness)
        , rate =
            if b.reaction > 0
              then x.rate + quarter * (wanted - x.rate)
              else x.rate
        , debt =
            x.debt
              + quarter
                * ( now.additionalBorrowing
                      + 0.5 * q.initialPublicDebt * (x.rate - neutralRate)
                  )
        }
      where
        anchor = inflationTarget + b.debtFear * within (-0.3) 2 x.debt
        dearness = (x.rate - x.inflation) - (neutralRate - inflationTarget)
        wanted =
          within (-0.02) 0.2 $
            neutralRate
              + b.reaction * (x.inflation - inflationTarget)
              + 0.5 * x.gap
    quarter = 0.25

within :: Double -> Double -> Double -> Double
within lo hi = max lo . min hi

-- | A forecast, reduced to what matters for decisions today, given its audience.
opinionOf :: Params -> Beliefs -> Sight -> Double -> Opinion
opinionOf q b now audience =
  Opinion
    { audience
    , inflationAhead = mean (map (.inflation) (take 8 course))
    , rateAhead = mean (map (.rate) course)
    , gapAhead = mean (map (.gap) (take 8 course))
    }
  where
    course = forecast q b now
    mean xs = sum xs / fromIntegral (length xs)

{- | How people divide their attention, given the recent mean squared error of each
forecaster. Nobody ever loses the whole audience.
-}
audiences :: [Double] -> [Double]
audiences errors = [0.05 + (1 - 0.05 * n) * x / sum merits | x <- merits]
  where
    n = fromIntegral (length errors)
    best = minimum errors
    -- In turbulent times everybody is wrong, and small differences matter less.
    tolerance = 0.01 * 0.01 + 0.5 * best
    merits = [exp (-(min 50 ((x - best) / tolerance))) | x <- errors]

data Forum = Forum
  { schools :: ![Beliefs]
  , ticks :: !Int
  , smoothed :: !Double
    -- ^ Inflation over the last months.
  , waiting :: ![(Int, [Forecast])]
    -- ^ What each forecaster said about a certain moment, oldest first.
  , mistakes :: ![Double]
  , current :: !Outlook
  }
  deriving (Show, Generic)
  deriving anyclass (Keep)

-- | What somebody said about a year from now.
data Forecast = Forecast{inflation, gap :: !Double}
  deriving (Show, Generic)
  deriving anyclass (Keep)

{- | The outlook on the economy, given its latest state. Forecasts are made once a month
and judged a year later. If nobody looks ahead, nobody asks.
-}
foresee :: Params -> SMGen -> MSF Identity (Maybe Snapshot) Outlook
foresee q = mealy (consult q) . convened

-- | Nobody has said anything yet.
convened :: SMGen -> Forum
convened gen =
  Forum
    { schools = map (beliefsOf gen) everybody
    , ticks = 0
    , smoothed = inflationTarget
    , waiting = []
    , mistakes = map (const 0) everybody
    , current = usualOutlook
    }
  where
    everybody = [minBound .. maxBound]

-- | One step of 'foresee'.
consult :: Params -> Maybe Snapshot -> Forum -> (Outlook, Forum)
consult q seen forum = case seen of
  _ | q.doctrine.foresight <= 0 -> (usualOutlook, forum)
  Nothing -> (forum.current, forum)
  Just x -> (next.current, next)
    where
      schools = forum.schools
      smoothed =
        forum.smoothed + 2 * timeStep * (x.flow.inflation - forum.smoothed)
      ticks = forum.ticks + 1
      next
        | ticks `mod` month == 0 = meeting
        | otherwise =
            Forum
              { schools
              , ticks
              , smoothed
              , waiting = forum.waiting
              , mistakes = forum.mistakes
              , current = forum.current
              }
      meeting =
        Forum
          { schools
          , ticks
          , smoothed
          , waiting =
              later
                <> [ ( ticks + stepsPerYear
                     , [ Forecast{inflation = m.inflation, gap = m.gap}
                       | b <- schools
                       , let m = forecast q b now !! 3
                       ]
                     )
                   ]
          , mistakes
          , current =
              outlookOf
                ( zipWith
                    (\b -> opinionOf q b now)
                    schools
                    (audiences mistakes)
                )
          }
      (due, later) = span ((<= ticks) . fst) forum.waiting
      mistakes = foldl' judge forum.mistakes (map snd due)
      -- A mistake is half forgotten after a year and a half.
      judge old said =
        [ e + (error' - e) * 0.5 / 12
        | (e, m) <- zip old said
        , let error' =
                (m.inflation - smoothed) ^ (2 :: Int)
                  + 0.25 * (m.gap - outputGap x) ^ (2 :: Int)
        ]
      now =
        Sight
          { recentInflation = smoothed
          , currentGap = outputGap x
          , currentRate = x.inputs.policy.policyRate
          , additionalDebt = s.publicDebt / usualIncome - q.initialPublicDebt
          , additionalBorrowing = s.foreseenTaxes / usualIncome
          , trustInPrices = s.priceTrust
          }
      s = x.state
      usualIncome =
        s.priceLevel * s.productivity * s.labourForce * normalEmployment
  where
    month = stepsPerYear `div` 12
    outlookOf = \case
      [record, promise, debt] -> Outlook{record, promise, debt}
      _ -> usualOutlook
