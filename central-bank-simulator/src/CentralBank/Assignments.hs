{-# LANGUAGE DeriveAnyClass #-}

{- | Countries whose true nature the player has to find out (docs/DESIGN.md §8.2).

The seed decides what a country is really like, so its name promises only what
everybody can see.
-}
module CentralBank.Assignments
  ( Assignment (..)
  , assignmentsFor
  , inCrisis
  , assign
  )
where

import Control.DeepSeq (NFData)
import Data.Either (isRight)
import Data.List (minimumBy, unfoldr)
import Data.Ord (comparing)
import GHC.Generics (Generic)
import System.Random.SplitMix (SMGen, nextDouble, splitSMGen)

import CentralBank.Countries (Mandate (..), empowered, predecessorYears)
import CentralBank.Disturbance
  ( Incident (..)
  , IncidentKind (..)
  , SupplyShock (..)
  , ordinary
  )
import CentralBank.Economy (Outcome (..), Regime (..), Snapshot (..), unrest)
import CentralBank.Economy.Params
import CentralBank.Economy.State (State (..))
import CentralBank.Fiscal
import CentralBank.Random (Seed, Streams (..), streams)
import CentralBank.Simulation

data Assignment
  = -- | Large public debt. Who earns the interest is hidden.
    IndebtedState
  | -- | A credit boom. Whether it can burst is hidden.
    BoomingFirms
  | -- | Resources will be short. For how long is hidden.
    ScarceResources
  | -- | A government set on saving. How stubbornly is hidden.
    ThriftyState
  | -- | Everything is hidden.
    UnknownLand
  | -- | A crisis is under way when the player takes office. How fragile the
    -- society and the banks are is hidden.
    FailingBanks
  | RunawayInflation
  | DeepDepression
  | CurrencyCrisis
  deriving (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving anyclass (NFData)

-- | A player who is the government cannot face a stubborn one.
assignmentsFor :: Mandate -> [Assignment]
assignmentsFor = \case
  WholeGovernment -> filter (/= ThriftyState) [minBound .. maxBound]
  _ -> [minBound .. maxBound]

{- | Whether the player takes office in the middle of a crisis. The predecessor has just
been dismissed because of it.
-}
inCrisis :: Assignment -> Bool
inCrisis = \case
  FailingBanks -> True
  RunawayInflation -> True
  DeepDepression -> True
  CurrencyCrisis -> True
  _ -> False

{- | The country that the seed picks. It always admits a steady state. A crisis is always
serious, but never so far gone that nobody could turn it around.
-}
assign :: Assignment -> Mandate -> Seed -> Scenario
assign assignment mandate seed
  | inCrisis assignment = first (hopeful <> grave <> closest)
  | otherwise = first [x | x <- candidates, isRight (calibrate x.params)]
  where
    first = foldr const (empowered mandate plain)
    -- Every candidate of a seed goes through the same events, so there are seeds under
    -- which none is as wanted. Then a worse crisis is better than no crisis.
    closest = case handovers of
      [] -> []
      _ ->
        [ fst
            ( minimumBy
                (comparing (\(_, now) -> abs (unrest now - 0.4)))
                handovers
            )
        ]
    grave = [x | (x, now) <- handovers, serious now]
    hopeful =
      [ x
      | (x, now) <- handovers
      , serious now
      , now.state.expectedInflation < 0.09
      ]
    serious now = unrest now >= 0.3 && unrest now < 0.5
    handovers = [(x, now) | x <- candidates, Just now <- [handedOver x]]
    -- The state on the day when the player takes office.
    handedOver x =
      case play x seed (predecessor x) (fromIntegral x.priorYears) of
        Right outcomes@(_ : _) | Running now <- last outcomes -> Just now
        _ -> Nothing
    candidates =
      map
        (empowered mandate . draw assignment)
        (take 200 (generators (streams seed).countryStream))
    generators = unfoldr (Just . splitSMGen)

plain :: Scenario
plain =
  baselineScenario
    { params = opened baseline
    , regime = Overthrowable
    , volatility = ordinary
    , priorYears = predecessorYears
    }

draw :: Assignment -> SMGen -> Scenario
draw assignment gen = case assignment of
  IndebtedState ->
    plain
      { params =
          common
            { investmentRateSensitivity = 3 `from` (0.05, 0.12)
            , consumptionRateSensitivity = 4 `from` (0, 0.1)
            , initialPublicDebt = 5 `from` (1.3, 1.7)
            , workerBondShare =
                if coin then 6 `from` (0.45, 0.6) else 6 `from` (0, 0.1)
            , workerDepositShare =
                if coin then 7 `from` (0.5, 0.6) else 7 `from` (0.2, 0.3)
            }
      }
  BoomingFirms ->
    plain
      { params =
          if coin
            then fragile
            else
              overstretched
                { confidenceProfitWeight = 5 `from` (0.4, 0.6)
                , confidenceUtilisationWeight = 6 `from` (0.4, 0.6)
                , defaultSensitivity = 9 `from` (10, 13)
                }
      , initialConfidence = 10 `from` (0.2, 0.4)
      }
  ScarceResources ->
    plain
      { params = common
      , shocks =
          [ let begins = 3 `from` (0.8, 1.8)
             in SupplyShock
                  { begins
                  , ends = begins + if coin then 4 `from` (0.6, 1) else 4 `from` (2.5, 3.5)
                  , capacityLoss = 5 `from` (0.08, 0.13)
                  , costPush = 6 `from` (0.03, 0.05)
                  }
          ]
      }
  ThriftyState ->
    plain
      { params = common
      , authority =
          IndependentGovernment
            moderate
              { austerity = 3 `from` (0.12, 0.3)
              , austerityBegins = 4 `from` (0.5, 2)
              , targetDeficit = 5 `from` (0, 0.015)
              , generosity = 0.2
              }
      }
  UnknownLand ->
    plain
      { params =
          Params
            { investmentRateSensitivity = 0 `from` (0.05, 0.3)
            , consumptionRateSensitivity = 1 `from` (0, 0.4)
            , investmentProfitSensitivity = 2 `from` (0.08, 0.15)
            , investmentUtilisationSensitivity = 3 `from` (0.03, 0.08)
            , investmentConfidenceSensitivity = 4 `from` (0.005, 0.022)
            , confidenceProfitWeight = 5 `from` (0.3, 1.1)
            , confidenceUtilisationWeight = 6 `from` (0.3, 1.1)
            , confidenceDebtWeight = 7 `from` (0.5, 1.5)
            , confidenceLag = 8 `from` (1, 3)
            , speculation = 9 `from` (0.02, 0.09)
            , defaultSensitivity = 10 `from` (10, 22)
            , workerWealthSpending = 11 `from` (0.02, 0.05)
            , ownerWealthSpending = 12 `from` (0.02, 0.05)
            , socialFragility = 13 `from` (0.4, 1.2)
            , initialPublicDebt = 14 `from` (0.4, 1.8)
            , initialFirmDebt = 15 `from` (0.4, 1.6)
            , workerBondShare = 16 `from` (0, 0.6)
            , workerDepositShare = 17 `from` (0.2, 0.6)
            , openness = 19 `from` (0.08, 0.3)
            , initialForeignReserves = 20 `from` (0.08, 0.25)
            , currencyFragility = 21 `from` (0.6, 1.4)
            , doctrine
            }
      , initialConfidence = 18 `from` (-0.3, 0.3)
      }
  FailingBanks ->
    plain
      { params =
          fragile
            { initialFirmDebt = 4 `from` (1.4, 1.6)
            }
      , initialConfidence = 0.3
      , blunder =
          Just
            Blunder
              { since = 10 `from` (-1.5, -0.8)
              , rate = quarters (11 `from` (0.08, 0.09))
              , spending = normalSpendingShare
              , intervention = 0
              }
      }
  RunawayInflation ->
    plain
      { params = common
      , priorYears = 5
      , shocks =
          [ SupplyShock
              { begins = -2
              , ends = 3 `from` (0.2, 1)
              , capacityLoss = 0.05
              , costPush = 4 `from` (0.08, 0.2)
              }
          ]
      , blunder =
          Just
            Blunder
              { since = 5 `from` (-5, -2.5)
              , rate = 0
              , spending = normalSpendingShare
              , intervention = 0
              }
      }
  DeepDepression ->
    plain
      { params = common
      , authority =
          IndependentGovernment
            moderate
              { austerity = 0.5
              , austerityBegins = -2.5
              , targetDeficit = 0
              , generosity = 0.2
              }
      , blunder =
          Just
            Blunder
              { since = -2.5
              , rate = quarters (3 `from` (0.06, 0.09))
              , spending = 4 `from` (0.15, 0.17)
              , intervention = 0
              }
      }
  CurrencyCrisis ->
    plain
      { priorYears = 4
      , params =
          common
            { openness = 3 `from` (0.25, 0.35)
            , initialForeignReserves = 4 `from` (0.08, 0.12)
            , currencyFragility = 5 `from` (0.7, 1.3)
            }
      , incidents =
          [ Incident
              { kind = CapitalFlight
              , begins = 6 `from` (-2, -1.2)
              , severity = 7 `from` (4, 7)
              }
          ]
      , blunder =
          Just
            Blunder
              { since = -4
              , rate = quarters (8 `from` (0.01, 0.02))
              , spending = normalSpendingShare
              , intervention = -0.05
              }
      }
  where
    dice = unfoldr (Just . nextDouble) gen
    coin = dice !! 0 < 0.5
    -- The nth number, scaled to an interval.
    from :: Int -> (Double, Double) -> Double
    n `from` (lo, hi) = lo + (hi - lo) * dice !! (n + 1)
    -- Central banks think in quarters of a per cent.
    quarters x = fromIntegral (round (400 * x) :: Int) / 400
    -- What differs a little everywhere.
    common =
      (opened baseline)
        { socialFragility = 0 `from` (0.4, 1.2)
        , investmentRateSensitivity = 1 `from` (0.12, 0.28)
        , consumptionRateSensitivity = 2 `from` (0.1, 0.3)
        , doctrine
        }
    -- Every country has its own economics, and its items roughly agree.
    doctrine =
      Doctrine
        { taxForesight = about 41
        , riskPremium = about 42
        , budgetRule = about 43
        , composure = about 44
        , foresight = about 45
        }
    about n = max 0 (min 1 (40 `from` (0, 1) + n `from` (-0.2, 0.2)))
    overstretched = common{initialFirmDebt = 4 `from` (1.3, 1.6)}
    fragile =
      overstretched
        { confidenceProfitWeight = 5 `from` (0.8, 1.1)
        , confidenceUtilisationWeight = 6 `from` (0.8, 1.1)
        , investmentConfidenceSensitivity = 7 `from` (0.015, 0.022)
        , speculation = 8 `from` (0.05, 0.09)
        , defaultSensitivity = 9 `from` (17, 22)
        }
