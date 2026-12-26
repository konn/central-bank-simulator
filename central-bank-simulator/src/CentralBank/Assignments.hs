{-# LANGUAGE DeriveAnyClass #-}

{- | Countries whose true nature the player has to find out (docs/DESIGN.md §8.2).

The seed decides what a country is really like, so its name promises only what
everybody can see.
-}
module CentralBank.Assignments
  ( Assignment (..)
  , assignmentsFor
  , assign
  )
where

import Control.DeepSeq (NFData)
import Data.Either (isRight)
import Data.List (unfoldr)
import GHC.Generics (Generic)
import System.Random.SplitMix (SMGen, nextDouble, splitSMGen)

import CentralBank.Countries (Mandate (..), empowered, predecessorYears)
import CentralBank.Disturbance (SupplyShock (..), ordinary)
import CentralBank.Economy (Regime (..))
import CentralBank.Economy.Params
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
  deriving (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving anyclass (NFData)

-- | A player who is the government cannot face a stubborn one.
assignmentsFor :: Mandate -> [Assignment]
assignmentsFor = \case
  WholeGovernment -> filter (/= ThriftyState) [minBound .. maxBound]
  _ -> [minBound .. maxBound]

-- | The country that the seed picks. It always admits a steady state.
assign :: Assignment -> Mandate -> Seed -> Scenario
assign assignment mandate seed =
  empowered mandate $
    case filter viable (take 100 candidates) of
      found : _ -> found
      [] -> plain
  where
    viable x = isRight (calibrate x.params)
    candidates = map (draw assignment) (generators (streams seed).countryStream)
    generators = unfoldr (Just . splitSMGen)

plain :: Scenario
plain =
  baselineScenario
    { regime = Overthrowable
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
            then
              overstretched
                { confidenceProfitWeight = 5 `from` (0.8, 1.1)
                , confidenceUtilisationWeight = 6 `from` (0.8, 1.1)
                , investmentConfidenceSensitivity = 7 `from` (0.015, 0.022)
                , speculation = 8 `from` (0.05, 0.09)
                , defaultSensitivity = 9 `from` (17, 22)
                }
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
            }
      , initialConfidence = 18 `from` (-0.3, 0.3)
      }
  where
    dice = unfoldr (Just . nextDouble) gen
    coin = dice !! 0 < 0.5
    -- The nth number, scaled to an interval.
    from :: Int -> (Double, Double) -> Double
    n `from` (lo, hi) = lo + (hi - lo) * dice !! (n + 1)
    -- What differs a little everywhere.
    common =
      baseline
        { socialFragility = 0 `from` (0.4, 1.2)
        , investmentRateSensitivity = 1 `from` (0.12, 0.28)
        , consumptionRateSensitivity = 2 `from` (0.1, 0.3)
        }
    overstretched = common{initialFirmDebt = 4 `from` (1.3, 1.6)}
