{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE DeriveAnyClass #-}

{- | Going on with a game in a later version of the program (docs/DESIGN.md §8.9).

What is kept of a country is its state. Whatever a later version misses there is worked out
from the facts that outlive every version: the decisions and the published statistics.
-}
module CentralBank.Revival
  ( -- * Keeping
    preserve
  , concise

    -- * Bringing back
  , Facts (..)
  , Revival (..)
  , revive
  , legible

    -- * The format
  , version
  , names
  )
where

import Control.Monad (guard)
import Data.Bits (xor)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust)
import Data.Proxy (Proxy (..))
import GHC.Generics

import CentralBank.Bubble (sober)
import CentralBank.Disturbance
import CentralBank.Economy hiding (Outcome (..))
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params
import CentralBank.Estimate
import CentralBank.Fiscal
import CentralBank.Foresight (Forum (..), convened)
import CentralBank.Game
import CentralBank.Glimpse
import CentralBank.Habits (Experience (..), inexperienced, severity)
import CentralBank.Keep
import CentralBank.Markets (Appraisal (..), Trading (..), conditions, opening)
import CentralBank.Random
import CentralBank.Replay
import CentralBank.Report (Report, alarmOf)
import CentralBank.Report qualified as Report
import CentralBank.Simulation
import CentralBank.Survey
import CentralBank.Wages (content)

-- | What a seed once made of a country. Later versions may draw another one from it.
data Nature = Nature
  { params :: Params
  , authority :: Authority
  , shocks :: [SupplyShock]
  , incidents :: [Incident]
  , priorYears :: Int
  , initialConfidence :: Double
  , blunder :: Maybe Blunder
  }
  deriving (Show, Generic)
  deriving anyclass (Keep)

natureOf :: Scenario -> Nature
natureOf x =
  Nature
    { params = x.params
    , authority = x.authority
    , shocks = x.shocks
    , incidents = x.incidents
    , priorYears = x.priorYears
    , initialConfidence = x.initialConfidence
    , blunder = x.blunder
    }

natured :: Nature -> Scenario -> Scenario
natured
  n
  Scenario
    { learning
    , honeymoon
    , debatable
    , gossiping
    , organised
    , regime
    , volatility
    } =
    Scenario
      { params = n.params
      , authority = n.authority
      , shocks = n.shocks
      , incidents = n.incidents
      , priorYears = n.priorYears
      , initialConfidence = n.initialConfidence
      , blunder = n.blunder
      , learning
      , honeymoon
      , debatable
      , gossiping
      , organised
      , regime
      , volatility
      }

-- * The format

{- | How to read what the earlier versions kept, one step per version. Renaming a field, or
giving it another meaning, needs such a step. Adding or removing one does not.
-}
migrations :: [Value -> Value]
migrations = []

version :: Int
version = length migrations + 1

-- | Every name that is in the players' browsers.
names :: [String]
names =
  ".version whole number"
    : map (".nature" <>) (outline (Proxy :: Proxy Nature))
      <> outline (Proxy :: Proxy Memory)

-- | 'Nothing' if it is from a later version than this one.
upgraded :: Value -> Maybe Value
upgraded kept = case field "version" kept >>= recallAll of
  Just n
    | n > version -> Nothing
    | n >= 1 -> Just (foldl' (\x f -> f x) kept (drop (n - 1) migrations))
  _ -> Just Nil

{- | The same state with fewer of the statistics that are still to be revised: one for each
month. 'revive' interpolates the others.
-}
concise :: Value -> Value
concise = within "survey" . within "recent" $ \case
  List xs ->
    List
      [ x
      | (n, x) <- zip [0 :: Int ..] xs
      , n `mod` month == 0 || n == length xs - 1
      ]
  x -> x
  where
    within name f = \case
      Record fields -> Record (Map.adjust f name fields)
      x -> x
    month = stepsPerYear `div` 12

-- | Whether this version can read what was kept. It cannot if it is from a later one.
legible :: Value -> Bool
legible = isJust . upgraded

{- | Everything that matters for the future of a game, unless it is over. The flag tells
whether the country is one that the seed has drawn.
-}
preserve :: Bool -> Game -> Maybe Value
preserve drawn g = case phase g of
  Over _ -> Nothing
  _ ->
    Just . Record . Map.fromList $
      ("version", keep version)
        : [("nature", keep (natureOf (setup g).scenario)) | drawn]
          <> case keep (memorise g) of
            Record sections -> Map.toList sections
            _ -> []

-- * Bringing back

-- | What is known about a game in every version.
data Facts = Facts
  { course :: !Course
  , published :: !(NonEmpty Report)
    -- ^ Newest first. Not all of them.
  , past :: [Snapshot]
    -- ^ What really happened before the present, newest first, if somebody still knows it.
  }

-- | How a game was brought back.
data Revival
  = -- | The state was complete.
    Intact
  | -- | The state was there, but this version needed more.
    Completed
  | -- | There was no state, but the same decisions lead to the same statistics.
    Retraced
  | -- | The state is a guess from the statistics.
    Estimated
  deriving (Show, Eq, Ord, Enum, Bounded)

{- | Go on with a game from its state, if there is any. 'Nothing' if the game is over, if
it is from a later version, or if nobody can govern such a country.
-}
revive :: Setup -> Facts -> Maybe Value -> Maybe (Revival, Game)
revive chosen facts kept = do
  guard (facts.course.stand `notElem` [Ended, Abandoned])
  value <- upgraded (fromMaybe Nil kept)
  nature <-
    recall (Just (natureOf chosen.scenario)) (field "nature" value)
  let setting = chosen{scenario = natured nature chosen.scenario}
      q = setting.scenario.params
  cal <- either (const Nothing) Just (calibrate q)
  let guess = guessed setting cal facts
      extent
        | isJust (recallAll value :: Maybe Memory) = Intact
        | isJust (field "economy" value >>= field "state") = Completed
        | otherwise = Estimated
  found <- recall (Just guess) (Just value)
  let place = found.economy
      memory
        | extent == Intact = found
        | otherwise =
            found
              { economy =
                  Position
                    { inputs = place.inputs
                    , state = reconciled q cal place.inputs place.state
                    , banksResolved = place.banksResolved
                    }
              }
      current =
        snapshotAt
          q
          cal
          facts.course.tick
          memory.economy.banksResolved
          memory.economy.inputs
          memory.economy.state
      g =
        relive
          setting
          cal
          facts.course.tick
          (reverse (actionsOf cal facts.course))
          (remembered facts memory current)
          facts.past
          memory
  guard (sound current)
  pure (extent, g)

-- | The decisions in chronological order.
actionsOf :: Calibration -> Course -> [(Int, Action)]
actionsOf cal course =
  drop 1 (scanl next (0, customaryFor cal) course.decisions)
  where
    next (_, before) (t, change) = (t, amend change before)

{- | What the statistics office knows about every instant since the first kept report. Most
of it lies between two kept ones.
-}
remembered :: Facts -> Memory -> Snapshot -> NonEmpty Observation
remembered facts memory current =
  Observation
    { truth = (observe current latestErrors latestPolls).truth
    , errors = latestErrors
    }
    :| [observation t | t <- [now - 1, now - 2 .. oldest]]
  where
    now = facts.course.tick
    reports = [(tickOf r, r) | r <- NonEmpty.toList facts.published]
    glimpses = [(x.tick, x) | x <- memory.survey.recent, x.tick <= now]
    oldest = minimum (now : map fst reports)
    (latestErrors, latestPolls) = case glimpses of
      (t, x) : _ | t == now -> (x.errors, x.approval)
      _ -> (Errors 0 0 0, (NonEmpty.head facts.published).approval)
    -- Both lists are consumed from the newest to the oldest for each instant. They have
    -- a few hundred elements at most.
    observation t = case between t glimpses of
      Just x ->
        Observation
          { truth =
              (withFigures x.figures figures){Report.approval = x.approval}
          , errors = x.errors
          }
      Nothing -> Observation{truth = figures, errors = Errors 0 0 0}
      where
        figures =
          (fromMaybe (NonEmpty.head facts.published) (between t reports))
            { Report.time = fromIntegral t * timeStep
            }

tickOf :: Report -> Int
tickOf r = round (r.time * fromIntegral stepsPerYear)

-- | The value at the given tick, from a list that starts with the newest.
between :: Blend a => Int -> [(Int, a)] -> Maybe a
between t = \case
  (b, y) : rest@((a, x) : _)
    | t >= b -> if t == b then Just y else Nothing
    | t >= a ->
        Just (blend (fromIntegral (t - a) / fromIntegral (b - a)) x y)
    | otherwise -> between t rest
  [(b, y)] | t == b -> Just y
  _ -> Nothing

-- | Weighted means. What is not a number is as it was before.
class Blend a where
  blend :: Double -> a -> a -> a
  default blend :: (Generic a, BlendRep (Rep a)) => Double -> a -> a -> a
  blend w x y = to (blendRep w (from x) (from y))

instance Blend Double where
  blend w x y = if w == 0 then x else x + w * (y - x)

instance Blend Int where
  blend _ x _ = x

instance Blend Report.Alarm where
  blend _ x _ = x

instance Blend a => Blend (Maybe a) where
  blend w x y = blend w <$> x <*> y

deriving anyclass instance Blend Report

deriving anyclass instance Blend Glimpse

deriving anyclass instance Blend Figures

deriving anyclass instance Blend Errors

class BlendRep f where
  blendRep :: Double -> f p -> f p -> f p

instance BlendRep f => BlendRep (M1 i c f) where
  blendRep w (M1 x) (M1 y) = M1 (blendRep w x y)

instance (BlendRep f, BlendRep g) => BlendRep (f :*: g) where
  blendRep w (a :*: b) (c :*: d) = blendRep w a c :*: blendRep w b d

instance Blend a => BlendRep (K1 i a) where
  blendRep w (K1 x) (K1 y) = K1 (blend w x y)

{- | The likely state, as far as the facts tell it. What they do not tell is as quiet as it
can be: no bubble, no wave, and nobody remembers anything.

Every part is a fallback of its own, and is worked out only if it is needed.
-}
guessed :: Setup -> Calibration -> Facts -> Memory
guessed chosen cal facts =
  Memory
    { economy =
        Position
          { inputs =
              present.inputs
                { disturbance = chance
                , markets =
                    usualMarkets
                      { shares = Quote latest.sharePrices latest.sharePrices
                      , land = Quote latest.landPrices latest.landPrices
                      }
                }
          , state = present.state
          , banksResolved = False
          }
    , cabinet =
        before
          { office =
              before.office
                { spending = latest.spendingShare
                , platform =
                    before.office.platform
                      { investmentPolicy = latest.investmentSupport
                      }
                , debtTax =
                    if q.doctrine.budgetRule > 0
                      then latest.taxRate - cal.normalTaxRate
                      else 0
                , measures =
                    [ Relief
                        { kind = CashPayment
                        , size = relief
                        , expires = now + 0.5
                        }
                    | let relief = latest.workerRelief + latest.ownerRelief
                    , relief > 0
                    ]
                , tick = age
                }
          }
    , bubble = sober gens
    , wages = content gens.wageStream
    , forum =
        (convened gens.beliefStream)
          { ticks = age
          , smoothed = latest.inflation
          }
    , noise =
        Noise
          { consumption =
              Wobble chance.consumptionNoise gens.consumptionStream
          , investment = atRest gens.investmentStream
          , pricing = Wobble chance.pricingNoise gens.pricingStream
          , currency = atRest gens.currencyStream
          }
    , incidents =
        let plot =
              unwritten
                (q.openness > 0)
                world.volatility
                (filter ((> now) . (.begins)) world.incidents)
                now
                gens.incidentStream
         in plot{happened = filter ((<= now) . (.begins)) world.incidents}
    , markets =
        (opening gens.tradingStream)
          { records = Just (conditions normal)
          , appraisal =
              Appraisal
                { shareWorth = logarithm latest.sharePrices
                , landWorth = logarithm latest.landPrices
                , shareExcess = 0
                , landExcess = 0
                }
          }
    , habits = inexperienced{known = habitsOf (severity q present)}
    , survey = Desk{bureau = staffed gens, recent = []}
    , council =
        Gossip{relations = bargainers world, mood = atRest gens.moodStream}
    , session =
        Agenda
          { situation = case facts.course.stand of
              Running -> Underway
              Offered -> Reappointed Regular
              _
                | facts.course.tick <= 0 -> InMeeting Inaugural
                | otherwise -> InMeeting Regular
          , settings
          , awaitingApproval = Nothing
          , alerted = alarmOf level
          , mistrusted = latest.debtAlarm
          , news = []
          , stirs = []
          }
    }
  where
    world = chosen.scenario
    q = world.params
    latest = NonEmpty.head facts.published
    now = fromIntegral facts.course.tick * timeStep
    level =
      latest.unrestOverBanks + latest.unrestOverPrices + latest.unrestOverJobs
    age = facts.course.tick + world.priorYears * stepsPerYear + 1
    before = installed world.authority gens
    actions = actionsOf cal facts.course
    settings = actionAt facts.course.tick
    actionAt t =
      maybe
        (customaryFor cal)
        (snd . NonEmpty.last)
        (NonEmpty.nonEmpty (takeWhile ((<= t) . fst) actions))
    policyAt r =
      ( action.policy
      , case world.authority of
          ConsolidatedGovernment -> action.wishes.bankSupport
          _ -> before.office.platform.temperament.rescueZeal
      )
      where
        action = actionAt (tickOf r)
    present = estimate q cal policyAt (NonEmpty.reverse facts.published)
    chance = present.inputs.disturbance
    normal =
      snapshotAt
        q
        cal
        0
        False
        (undisturbed neutralPolicy (neutralFiscal cal))
        cal.initialState
    logarithm x = if x > 0 then log x else 0
    -- The same numbers as at the beginning would repeat what has already happened.
    gens =
      streams $ case chosen.seed of
        Seed x ->
          Seed (x `xor` (fromIntegral (age + 1) * 0x9e3779b97f4a7c15))
