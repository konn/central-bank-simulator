{-# LANGUAGE DeriveAnyClass #-}

{- | Behavioural coefficients, and the calibration that makes the initial state
an exact balanced-growth path (docs/DESIGN.md §5.12).
-}
module CentralBank.Economy.Params
  ( -- * Coefficients that vary between countries
    Params (..)
  , Doctrine (..)
  , leaning
  , baseline
  , opened

    -- * Calibration
  , Calibration (..)
  , CalibrationError (..)
  , calibrate

    -- * Coefficients shared by every country
  , productivityGrowth
  , labourGrowth
  , realGrowth
  , inflationTarget
  , nominalGrowth
  , depreciation
  , capitalRatio
  , normalEmployment
  , normalWageShare
  , benefitRatio
  , normalDefaultRate
  , neutralRate
  , normalBondShare
  , normalSpendingShare
  , normalCapitalAdequacy
  )
where

import Control.DeepSeq (NFData)
import GHC.Generics (Generic)

import CentralBank.Economy.State (State (..))
import CentralBank.Keep (Keep)

{- | How far the country follows standard economics, item by item (docs/DESIGN.md §5.15).
Everything is between 0, the MMT-like model of this game, and 1. The accounts are the
same everywhere, and none of these matters while public debt grows in line with GDP.
-}
data Doctrine = Doctrine
  { taxForesight :: !Double
    -- ^ \(\omega_{\mathrm{tax}}\): how much of a deficit and of additional public debt
    -- households regard as taxes that they will have to pay.
  , riskPremium :: !Double
    -- ^ \(\omega_{\mathrm{risk}}\): how much more investors want for lending to a government
    -- with more debt.
  , budgetRule :: !Double
    -- ^ \(\omega_{\mathrm{rule}}\): how firmly an independent government taxes to keep its
    -- debt stable.
  , composure :: !Double
    -- ^ \(\omega_{\mathrm{calm}}\): how little moods and speculation amplify the cycle.
  , foresight :: !Double
    -- ^ \(\omega_{\mathrm{ahead}}\): the share of people who act on forecasts instead of
    -- experience.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

-- | The same degree for every item.
leaning :: Double -> Doctrine
leaning x = Doctrine x x x x x

data Params = Params
  { investmentRateSensitivity :: !Double
    -- ^ \(\kappa_r\)
  , consumptionRateSensitivity :: !Double
    -- ^ \(\alpha_r\)
  , investmentProfitSensitivity :: !Double
    -- ^ \(\kappa_\Pi\)
  , investmentUtilisationSensitivity :: !Double
    -- ^ \(\kappa_u\)
  , investmentConfidenceSensitivity :: !Double
    -- ^ \(\kappa_m\)
  , confidenceProfitWeight :: !Double
    -- ^ \(k_1\)
  , confidenceUtilisationWeight :: !Double
    -- ^ \(k_2\)
  , confidenceDebtWeight :: !Double
    -- ^ \(k_3\)
  , confidenceLag :: !Double
    -- ^ \(\tau_m\), in years
  , speculation :: !Double
    -- ^ \(\sigma\)
  , defaultSensitivity :: !Double
    -- ^ \(\chi\)
  , workerWealthSpending :: !Double
    -- ^ \(\alpha_{V,\mathrm{wk}}\)
  , ownerWealthSpending :: !Double
    -- ^ \(\alpha_{V,\mathrm{as}}\)
  , socialFragility :: !Double
    -- ^ \(\kappa_X\)
  , initialPublicDebt :: !Double
    -- ^ Relative to GDP.
  , initialFirmDebt :: !Double
    -- ^ Relative to GDP.
  , workerBondShare :: !Double
    -- ^ The workers' share of the bonds that households hold.
  , workerDepositShare :: !Double
    -- ^ The workers' share of deposits.
  , openness :: !Double
    -- ^ \(\mu\): the normal share of imports in spending. Zero for a closed economy.
  , initialForeignReserves :: !Double
    -- ^ Relative to GDP.
  , currencyFragility :: !Double
    -- ^ \(\kappa_e\): how strongly distrust drives money out of the country.
  , doctrine :: !Doctrine
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

baseline :: Params
baseline =
  Params
    { investmentRateSensitivity = 0.2
    , consumptionRateSensitivity = 0.2
    , investmentProfitSensitivity = 0.12
    , investmentUtilisationSensitivity = 0.06
    , investmentConfidenceSensitivity = 0.01
    , confidenceProfitWeight = 0.4
    , confidenceUtilisationWeight = 0.4
    , confidenceDebtWeight = 1
    , confidenceLag = 1.5
    , speculation = 0.03
    , defaultSensitivity = 15
    , workerWealthSpending = 0.04
    , ownerWealthSpending = 0.04
    , socialFragility = 0.8
    , initialPublicDebt = 0.8
    , initialFirmDebt = 0.8
    , workerBondShare = 0.2
    , workerDepositShare = 0.35
    , openness = 0
    , initialForeignReserves = 0
    , currencyFragility = 1
    , doctrine = leaning 0
    }

-- | Let a country trade with the rest of the world.
opened :: Params -> Params
opened q = q{openness = 0.15, initialForeignReserves = 0.15}

productivityGrowth
  , labourGrowth
  , realGrowth
  , inflationTarget
  , nominalGrowth :: Double
productivityGrowth = 0.015
labourGrowth = 0.005
realGrowth = productivityGrowth + labourGrowth
inflationTarget = 0.02
nominalGrowth = realGrowth + inflationTarget

depreciation, capitalRatio, normalEmployment, normalWageShare :: Double
depreciation = 0.05
capitalRatio = 2.5
normalEmployment = 0.95
normalWageShare = 0.65

-- | Unemployment benefit relative to the wage.
benefitRatio :: Double
benefitRatio = 0.4

normalDefaultRate
  , neutralRate
  , normalBondShare
  , normalSpendingShare
  , normalCapitalAdequacy
    :: Double
normalDefaultRate = 0.005
neutralRate = 0.03
normalBondShare = 0.25
normalSpendingShare = 0.2
normalCapitalAdequacy = 0.1

-- | Values derived from 'Params' so that the initial state is a steady state.
data Calibration = Calibration
  { firmPayout :: !Double
    -- ^ \(\eta\)
  , normalTaxRate :: !Double
    -- ^ \(\tau\)
  , workerPropensity :: !Double
    -- ^ \(c_{\mathrm{wk}}\)
  , ownerPropensity :: !Double
    -- ^ \(c_{\mathrm{as}}\)
  , normalProfitShare :: !Double
  , normalDebtService :: !Double
  , normalLoanRate :: !Double
  , workerBondPreference :: !Double
  , ownerBondPreference :: !Double
  , reserveNeed :: !Double
    -- ^ The reserves that banks need for their payments, relative to deposits.
  , initialState :: !(State Double)
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

-- | A derived coefficient fell outside its meaningful range.
data CalibrationError = OutOfRange !String !Double
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

{- | Solve for the coefficients that put the initial state on the balanced-growth
path. Fails if the requested balance sheets admit no meaningful solution.
-}
calibrate :: Params -> Either CalibrationError Calibration
calibrate q = do
  _ <- within "firm payout ratio" 0 2 firmPayout
  _ <- within "tax rate" 0 0.9 normalTaxRate
  _ <- within "worker propensity to consume" 0 1 workerPropensity
  _ <- within "owner propensity to consume" 0 1 ownerPropensity
  _ <- within "bank dividend" 0 1 bankDividend
  pure Calibration{..}
  where
    within name lo hi x
      | x >= lo && x <= hi = Right x
      | otherwise = Left (OutOfRange name x)
    normalLoanRate = 0.05
    depositRate = 0.01
    bondRate = 0.035
    -- Balance sheets, with nominal GDP normalised to one.
    loans = q.initialFirmDebt
    bonds = q.initialPublicDebt
    centralBankHeld = normalBondShare * bonds
    householdHeld = 0.375 * bonds
    bankHeld = bonds - householdHeld - centralBankHeld
    equity = normalCapitalAdequacy * loans
    deposits = loans + bonds - householdHeld - equity
    workerBonds = q.workerBondShare * householdHeld
    ownerBonds = householdHeld - workerBonds
    workerDeposits = q.workerDepositShare * deposits
    ownerDeposits = deposits - workerDeposits
    workerWealth = workerDeposits + workerBonds
    ownerWealth = ownerDeposits + ownerBonds
    -- Firms and banks.
    investment = (realGrowth + depreciation) * capitalRatio
    normalProfitShare = 1 - normalWageShare - normalLoanRate * loans
    normalDebtService = normalLoanRate * loans / (1 - normalWageShare)
    firmDividend =
      nominalGrowth * loans
        - investment
        + normalProfitShare
        + normalDefaultRate * loans
    firmPayout = firmDividend / normalProfitShare
    bankProfit =
      normalLoanRate * loans
        + bondRate * bankHeld
        + neutralRate * centralBankHeld
        - depositRate * deposits
        - normalDefaultRate * loans
    bankDividend = bankProfit - nominalGrowth * equity
    -- Households and the government.
    benefits = benefitRatio * normalWageShare * (1 / normalEmployment - 1)
    workerIncome =
      normalWageShare
        + benefits
        + depositRate * workerDeposits
        + bondRate * workerBonds
    ownerIncome =
      firmDividend
        + bankDividend
        + depositRate * ownerDeposits
        + bondRate * ownerBonds
    normalTaxRate =
      ( normalSpendingShare
          + benefits
          + bondRate * bonds
          - (bondRate - neutralRate) * centralBankHeld
          - nominalGrowth * bonds
      )
        / (workerIncome + ownerIncome)
    workerNet = (1 - normalTaxRate) * workerIncome
    ownerNet = (1 - normalTaxRate) * ownerIncome
    workerPropensity =
      (workerNet - (nominalGrowth + q.workerWealthSpending) * workerWealth)
        / workerNet
    ownerPropensity =
      (ownerNet - (nominalGrowth + q.ownerWealthSpending) * ownerWealth)
        / ownerNet
    workerBondPreference = workerBonds / workerWealth
    ownerBondPreference = ownerBonds / ownerWealth
    reserveNeed = min 0.05 (0.5 * centralBankHeld / deposits)
    initialState =
      State
        { capital = capitalRatio
        , productivity = 1
        , labourForce = 1 / normalEmployment
        , wage = normalWageShare
        , priceLevel = 1
        , firmDebt = loans
        , bankEquity = equity
        , publicDebt = bonds
        , centralBankBonds = centralBankHeld
        , publicStake = 0
        , ownerCash = 0
        , exchangeRate = 1
        , foreignPrices = 1
          -- Foreigners were paid for the foreign reserves with deposits, and trade
          -- is balanced, so nobody is in debt abroad on balance.
        , foreignReserves = q.initialForeignReserves
        , reserveMoney = q.initialForeignReserves
        , foreignDeposits = q.initialForeignReserves
        , averageBondRate = bondRate
        , expectedPolicyRate = neutralRate
        , workerExpectedIncome = workerNet
        , ownerExpectedIncome = ownerNet
        , foreseenTaxes = 0
        , expectedInflation = inflationTarget
        , confidence = 0
        , priceTrust = 0.8
        , jobTrust = 0.8
        , financeTrust = 0.8
        , financeUnrest = 0
        , priceUnrest = 0
        , jobUnrest = 0
        , doubt = 0
        , ..
        }
