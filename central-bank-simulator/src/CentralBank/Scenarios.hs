{- | The focal situations of the design (docs/DESIGN.md §6), as controlled experiments:
no fluctuations, and a government that does nothing unless stated otherwise.
-}
module CentralBank.Scenarios
  ( controlled
  , ruleOfThumb

    -- * The rate-hike paradox
  , conventional
  , concentratedWealth
  , sharedWealth

    -- * Private debt boom and bust
  , fragile

    -- * Supply-constrained inflation
  , supplyCrunch

    -- * Clash with austerity
  , austere
  )
where

import CentralBank.Disturbance
import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params
import CentralBank.Economy.State (State (..))
import CentralBank.Fiscal
import CentralBank.Simulation

-- | An economy without fluctuations and with a passive government.
controlled :: Params -> Scenario
controlled params =
  baselineScenario
    { params
    , authority = ConsolidatedGovernment
    , volatility = still
    }

-- | Ordinary, sensible governance: lean against expected inflation and past unemployment,
-- and help banks that run out of reserves.
ruleOfThumb :: Strategy
ruleOfThumb cal _ seen =
  Action
    { policy =
        neutralPolicy
          { policyRate = maybe neutralRate rate seen
          , emergencyLending = if maybe False short seen then 1 else 0
          }
    , wishes = neutralFiscal cal
    , appeal = silent
    }
  where
    short x = x.flow.emergencyLoans > 0
    rate x =
      max 0 . min 0.12 $
        neutralRate
          + 1.5 * (x.state.expectedInflation - inflationTarget)
          - 0.02 * (1 - x.state.jobTrust)

-- | Interest rates work the way textbooks say.
conventional :: Scenario
conventional = controlled baseline

-- | Rates hardly affect spending, public debt is large, and the asset owners hold it.
concentratedWealth :: Scenario
concentratedWealth =
  controlled
    insensitive
      { workerBondShare = 0
      , workerDepositShare = 0.25
      , ownerWealthSpending = 0.05
      }

-- | As 'concentratedWealth', but workers own most of the interest-bearing assets.
sharedWealth :: Scenario
sharedWealth =
  controlled insensitive{workerBondShare = 0.6, workerDepositShare = 0.6}

insensitive :: Params
insensitive =
  baseline
    { investmentRateSensitivity = 0.08
    , consumptionRateSensitivity = 0.05
    , initialPublicDebt = 1.5
    }

-- | Heavily indebted firms in the middle of a boom.
fragile :: Scenario
fragile =
  (controlled params){initialConfidence = 0.3}
  where
    params =
      baseline
        { confidenceProfitWeight = 1
        , confidenceUtilisationWeight = 1
        , investmentConfidenceSensitivity = 0.02
        , speculation = 0.08
        , defaultSensitivity = 20
        , initialFirmDebt = 1.6
        }

-- | Two years of resource shortage.
supplyCrunch :: Scenario
supplyCrunch =
  conventional
    { shocks =
        [ SupplyShock
            { begins = 1
            , ends = 3
            , capacityLoss = 0.12
            , costPush = 0.05
            }
        ]
    }

-- | From the second year on, the government insists on a balanced budget.
austere :: Scenario
austere =
  conventional
    { authority =
        IndependentGovernment
          moderate
            { austerity = 0.3
            , austerityBegins = 1
            , targetDeficit = 0
            , generosity = 0
            }
    }
