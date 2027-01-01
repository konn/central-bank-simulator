{-# LANGUAGE DeriveAnyClass #-}

{- | The behavioural equations of the economy (docs/DESIGN.md §5).

Nothing here knows who decides fiscal policy: that is the job of
"CentralBank.Fiscal", which supplies 'FiscalInput'.
-}
module CentralBank.Economy.Dynamics
  ( -- * Inputs
    Inputs (..)
  , PolicyInput (..)
  , neutralPolicy
  , cripplingShortage
  , FiscalInput (..)
  , neutralFiscal
  , Disturbance (..)
  , calm
  , together
  , Opinion (..)
  , Outlook (..)
  , usualOutlook
  , consensus
  , Habits (..)
  , Habit (..)
  , unshaped
  , degreeOf
  , habitsOf
  , plasticity
  , shaped
  , Quote (..)
  , Markets (..)
  , usualMarkets

    -- * Equations
  , Flows (..)
  , flows
  , derivative
  , priceWeight
  , jobWeight
  , financeWeight
  , Demand (..)
  , solveDemand

    -- * Bank resolution
  , resolveBanks
  )
where

import Control.DeepSeq (NFData)
import GHC.Generics (Generic)

import CentralBank.Economy.Params
import CentralBank.Economy.State (State (..))
import CentralBank.Keep (Keep)

-- | What the central bank decides.
data PolicyInput = PolicyInput
  { policyRate :: !Double
  , bondShareTarget :: !Double
    -- ^ Share of public debt that the central bank aims to hold.
  , reserveRemuneration :: !Double
    -- ^ \(\varrho_{\mathrm{res}}\): the rate paid on reserves, relative to the policy rate.
  , capitalRequirement :: !Double
    -- ^ \(\kappa_{\mathrm{cap}}\): the capital that banks have to aim for, relative to loans.
  , emergencyLending :: !Double
    -- ^ \(\ell\): how readily banks that run out of reserves get them, from 0 to 1.
  , intervention :: !Double
    -- ^ \(\theta_{\mathrm{fx}}\): foreign money bought, which weakens the currency, as an
    -- annual rate relative to GDP. Negative if it is sold.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

-- | Without help, banks stop lending when they are short of reserves by this share of
-- deposits.
cripplingShortage :: Double
cripplingShortage = 0.15

neutralPolicy :: PolicyInput
neutralPolicy =
  PolicyInput
    { policyRate = neutralRate
    , bondShareTarget = normalBondShare
    , reserveRemuneration = 1
    , capitalRequirement = normalCapitalAdequacy
    , emergencyLending = 0
    , intervention = 0
    }

-- | What the government decides, whoever that is.
data FiscalInput = FiscalInput
  { spendingShare :: !Double
    -- ^ Government purchases relative to output at normal employment.
  , taxRate :: !Double
  , workerRelief :: !Double
    -- ^ Untaxed one-off payments to workers, as an annual rate relative to GDP.
  , ownerRelief :: !Double
  , bankSupport :: !Double
    -- ^ \(\iota\): how fast the government recapitalises weak banks.
  , investmentSupport :: !Double
    -- ^ \(\varsigma\): the share of the cost of investment that the government
    -- pays. Negative if it taxes investment instead.
  , jobGuarantee :: !Double
    -- ^ \(\theta_{\mathrm{jg}}\): the share of the unemployed who are offered public work.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

-- | Fiscal settings that keep the initial state on its balanced-growth path.
neutralFiscal :: Calibration -> FiscalInput
neutralFiscal cal =
  FiscalInput
    { spendingShare = normalSpendingShare
    , taxRate = cal.normalTaxRate
    , workerRelief = 0
    , ownerRelief = 0
    , bankSupport = 1
    , investmentSupport = 0
    , jobGuarantee = 0
    }

-- | Everything that nobody decides.
data Disturbance = Disturbance
  { capacityLoss :: !Double
  , costPush :: !Double
  , consumptionNoise :: !Double
  , investmentNoise :: !Double
  , pricingNoise :: !Double
  , flight :: !Double
    -- ^ Share of the owners' deposits that they would rather hold in cash.
  , outflow :: !Double
    -- ^ How much weaker the currency has to be for investors to stay, relative to its
    -- usual value.
  , worldDemand :: !Double
    -- ^ The change of exports at an unchanged exchange rate, relative to the usual.
  , foreignRate :: !Double
    -- ^ The interest rate abroad, minus its usual level.
  , exuberance :: !Double
    -- ^ How much more, or less, confident firms are than their business justifies.
  , marketMood :: !Double
    -- ^ By how much news lifts share prices, as a logarithm. The economy ignores it.
  , wagePush :: !Double
    -- ^ By how much a wave of wage demands (§5.21) speeds up wages, per year.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

calm :: Disturbance
calm = Disturbance 0 0 0 0 0 0 0 0 0 0 0 0

-- | The effects of two causes at once.
together :: Disturbance -> Disturbance -> Disturbance
together a b =
  Disturbance
    { capacityLoss = min 0.9 (a.capacityLoss + b.capacityLoss)
    , costPush = a.costPush + b.costPush
    , consumptionNoise = a.consumptionNoise + b.consumptionNoise
    , investmentNoise = a.investmentNoise + b.investmentNoise
    , pricingNoise = a.pricingNoise + b.pricingNoise
    , flight = a.flight + b.flight
    , outflow = a.outflow + b.outflow
    , worldDemand = a.worldDemand + b.worldDemand
    , foreignRate = a.foreignRate + b.foreignRate
    , exuberance = a.exuberance + b.exuberance
    , marketMood = a.marketMood + b.marketMood
    , wagePush = a.wagePush + b.wagePush
    }

-- | What a forecaster expects of the coming years.
data Opinion = Opinion
  { audience :: !Double
    -- ^ The share of those who look ahead that listens to it.
  , inflationAhead :: !Double
    -- ^ On average over two years.
  , rateAhead :: !Double
    -- ^ The policy rate, on average over three years.
  , gapAhead :: !Double
    -- ^ The output gap, on average over two years.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

-- | The forecasters, by what they go by (§5.16). Their audiences add up to one.
data Outlook = Outlook{record, promise, debt :: !Opinion}
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

-- | Everything stays as it always was.
usualOutlook :: Outlook
usualOutlook = Outlook{record = usual, promise = usual, debt = usual}
  where
    usual =
      Opinion
        { audience = 1 / 3
        , inflationAhead = inflationTarget
        , rateAhead = neutralRate
        , gapAhead = 0
        }

-- | What people expect on average.
consensus :: (Opinion -> Double) -> Outlook -> Double
consensus f x = sum [y.audience * f y | y <- [x.record, x.promise, x.debt]]

{- | What experience has made of the nature of a country (§5.20), each from -1 to 1. Zero is
how it was when the player took office.
-}
data Habits = Habits
  { boldness :: !Double
    -- ^ How easily a boom makes firms confident and lets them speculate.
  , alertness :: !Double
    -- ^ How many people look ahead.
  , flightiness :: !Double
    -- ^ How readily money leaves the country.
  , brittleness :: !Double
    -- ^ How little it takes to unsettle society.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

data Habit = Boldness | Alertness | Flightiness | Brittleness
  deriving (Show, Eq, Ord, Enum, Bounded, Generic)
  deriving anyclass (NFData, Keep)

unshaped :: Habits
unshaped = Habits 0 0 0 0

degreeOf :: Habit -> Habits -> Double
degreeOf = \case
  Boldness -> (.boldness)
  Alertness -> (.alertness)
  Flightiness -> (.flightiness)
  Brittleness -> (.brittleness)

habitsOf :: (Habit -> Double) -> Habits
habitsOf f =
  Habits
    { boldness = f Boldness
    , alertness = f Alertness
    , flightiness = f Flightiness
    , brittleness = f Brittleness
    }

-- | How far experience can change a coefficient, relative to what it was.
plasticity :: Double
plasticity = 0.25

-- | The coefficients of a country with these habits.
shaped :: Habits -> Params -> Params
shaped h q =
  q
    { confidenceProfitWeight = by h.boldness q.confidenceProfitWeight
    , confidenceUtilisationWeight = by h.boldness q.confidenceUtilisationWeight
    , speculation = by h.boldness q.speculation
    , currencyFragility = by h.flightiness q.currencyFragility
    , socialFragility = by h.brittleness q.socialFragility
    , doctrine =
        q.doctrine{foresight = min 1 (by h.alertness q.doctrine.foresight)}
    }
  where
    by degree x = (1 + plasticity * degree) * x

-- | A price, and what it would be if nobody speculated. One is the usual level.
data Quote = Quote{price, worth :: !Double}
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

{- | The prices of assets, which grow with the economy in normal times. They only show what
is going on: the economy does not react to them.
-}
data Markets = Markets
  { shares, land :: !Quote
  , frenzy :: !(Maybe Double)
    -- ^ For how many years a bubble has been growing.
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

usualMarkets :: Markets
usualMarkets = Markets{shares = Quote 1 1, land = Quote 1 1, frenzy = Nothing}

data Inputs = Inputs
  { policy :: !PolicyInput
  , fiscal :: !FiscalInput
  , disturbance :: !Disturbance
  , outlook :: !Outlook
  , markets :: !Markets
  , independence :: !Double
    -- ^ How far people believe that the central bank makes up its own mind (§5.19), from 0
    -- to 1.
  , habits :: !Habits
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData, Keep)

{- | Everything that follows from the state and the inputs at one instant.
Amounts are nominal annual rates unless noted otherwise.
-}
data Flows = Flows
  { longRate, loanRate, depositRate :: !Double
  , debtPremium :: !Double
    -- ^ The part of the long rate that makes up for the risk of public debt.
  , debtStrain :: !Double
    -- ^ How much public debt worries investors, from 0 to 1.
  , realDemand, realCapacity, realOutput :: !Double
  , workerConsumption, ownerConsumption :: !Double
    -- ^ Real.
  , realInvestment, realPurchases :: !Double
  , nominalOutput :: !Double
  , employmentRate, wageShare, profitShare, debtServiceRatio :: !Double
  , guaranteedShare :: !Double
    -- ^ Labour force in guaranteed public jobs. Not part of 'employmentRate'.
  , inflation, wageGrowth :: !Double
  , creditSupply :: !Double
    -- ^ \(s_{\mathrm{credit}}\), from 0 (no lending) to 1.
  , liquidity :: !Double
    -- ^ How far banks can lend with the reserves that they have, from 0 to 1.
  , wageBill
    , benefits
    , guaranteeWages
    , firmProfit
    , firmDividend
    , speculativePayout :: !Double
  , defaults, bankProfit, bankDividend :: !Double
  , capitalInjection, stakeRepayment :: !Double
  , workerIncome, ownerIncome :: !Double
    -- ^ Before tax.
  , workerNetIncome, ownerNetIncome :: !Double
    -- ^ After tax, including relief payments.
  , publicInterest :: !Double
    -- ^ Interest paid by the government and the central bank together.
  , deficit :: !Double
  , investmentGrants :: !Double
    -- ^ What the government pays towards investment, or takes from it if negative.
  , debtIssue :: !Double
    -- ^ The deficit plus net bank recapitalisation.
  , centralBankPurchases, workerBondPurchases, ownerBondPurchases :: !Double
  , bankBonds, reserves, emergencyLoans :: !Double
    -- ^ Stocks held by banks, and owed to the central bank, determined as residuals.
  , reserveCover :: !Double
    -- ^ Reserves without emergency loans, relative to deposits.
  , cashWithdrawals :: !Double
  , realExchangeRate :: !Double
    -- ^ \(\epsilon\): foreign prices relative to domestic ones, in the same money.
  , exchangeRateGrowth :: !Double
  , realExports, realImports :: !Double
  , termsOfTradeLoss :: !Double
    -- ^ What imports cost more than at the usual exchange rate.
  , currentAccount :: !Double
    -- ^ Net lending to the rest of the world.
  , intervening :: !Double
    -- ^ Foreign money bought beyond what keeps the reserves in line with GDP.
  , foreignPurchases :: !Double
    -- ^ All foreign money bought by the central bank.
  , trust :: !Double
  }
  deriving (Show, Eq, Generic)
  deriving anyclass (NFData)

-- | Demand that does not depend on output, and the investment function.
data Demand = Demand
  { autonomous :: !Double
    -- ^ Consumption, government purchases and net exports. Must be positive.
  , scale :: !Double
  , intercept :: !Double
  , slope :: !Double
  , interestDrag :: !Double
  }
  deriving (Show, Eq)

{- | Solve \(z = A + S \max(0, a + b z - c / z)\) for total demand \(z\).

The upper root of the underlying quadratic is the stable one. If investment
would be negative there, only autonomous demand is left.
-}
solveDemand :: Demand -> Double
solveDemand d
  | discriminant >= 0 && upperRoot > d.autonomous = upperRoot
  | otherwise = d.autonomous
  where
    a = 1 - d.scale * d.slope
    b = d.autonomous + d.scale * d.intercept
    c = d.scale * d.interestDrag
    discriminant = b * b - 4 * a * c
    upperRoot = (b + sqrt discriminant) / (2 * a)

flows :: Params -> Calibration -> Inputs -> State Double -> Flows
flows native cal Inputs{policy, fiscal, disturbance, outlook, habits} s =
  Flows{..}
  where
    q = shaped habits native
    p = s.priceLevel
    r = policy.policyRate
    -- Interest rates (§5.1).
    longRate =
      s.expectedPolicyRate
        + 0.005
        - 0.03 * (s.centralBankBonds / s.publicDebt - normalBondShare)
        + debtPremium
    -- What standard economics adds (§5.15).
    debtPremium =
      q.doctrine.riskPremium
        * ( max (-0.01) (min 0.1 (0.04 * excessDebt / (p * normalOutput)))
              + 0.12 * s.doubt * s.doubt
          )
    excessDebt = s.publicDebt - q.initialPublicDebt * p * normalOutput
    animalSpirits = 1 - 0.8 * q.doctrine.composure
    -- What people who look ahead make of the coming demand (§5.16).
    prospect = q.doctrine.foresight * consensus (.gapAhead) outlook
    loanRate =
      0.5 * r
        + 0.5 * (longRate - 0.005)
        + 0.02
        + 0.15 * (policy.capitalRequirement - normalCapitalAdequacy)
    depositRate = max 0 (0.7 * r - 0.011)
    -- The rest of the world (§5.14).
    realExchangeRate = s.exchangeRate * s.foreignPrices / p
    logExchangeRate = log realExchangeRate
    importPrice = realExchangeRate * (1 + 2 * disturbance.costPush)
    importShare = min 0.8 (q.openness * exp (-(0.6 * logExchangeRate)))
    exportDemand =
      q.openness
        * normalOutput
        * exp (0.9 * logExchangeRate)
        * max 0 (1 + disturbance.worldDemand)
    -- Demand and output (§5.2).
    creditSupply =
      liquidity * clip ((s.bankEquity / s.firmDebt - resolutionRatio) / 0.05)
    workerWealth = s.workerDeposits + s.workerBonds
    ownerWealth = s.ownerDeposits + s.ownerBonds + s.ownerCash
    thrift =
      max 0.3 (1 - q.consumptionRateSensitivity * realRateGap)
        * exp disturbance.consumptionNoise
    realRateGap = (r - s.expectedInflation) - (neutralRate - inflationTarget)
    -- Everybody expects to pay future taxes in proportion to income.
    desiredBy propensity income spending wealth =
      max (0.3 * usual) (usual - prudence) / p * thrift
      where
        usual = propensity * income * (1 + 0.15 * prospect) + spending * wealth
        prudence =
          q.doctrine.taxForesight
            * (income / (s.workerExpectedIncome + s.ownerExpectedIncome))
            * (propensity * s.foreseenTaxes + spending * excessDebt)
    workerDesired =
      desiredBy
        cal.workerPropensity
        s.workerExpectedIncome
        q.workerWealthSpending
        workerWealth
    ownerDesired =
      desiredBy
        cal.ownerPropensity
        s.ownerExpectedIncome
        q.ownerWealthSpending
        ownerWealth
    normalOutput = s.productivity * s.labourForce * normalEmployment
    desiredPurchases = fiscal.spendingShare * normalOutput
    normalCapacity = s.capital / capitalRatio
    wageShare = s.wage / (s.productivity * p)
    atHome = workerDesired + ownerDesired + desiredPurchases
    realDemand =
      solveDemand
        Demand
          { autonomous = (1 - importShare) * atHome + exportDemand
          , scale = (1 - importShare) * s.capital * creditSupply
          , intercept =
              realGrowth
                + depreciation
                + q.investmentProfitSensitivity
                  * (1 - wageShare - importLoss - cal.normalProfitShare)
                - q.investmentUtilisationSensitivity
                - q.investmentRateSensitivity
                  * ( (loanRate - s.expectedInflation)
                        - (cal.normalLoanRate - inflationTarget)
                    )
                + animalSpirits
                  * q.investmentConfidenceSensitivity
                  * s.confidence
                + 0.05 * prospect
                -- Firms spend the support on top of what they would invest anyway.
                + fiscal.investmentSupport * (realGrowth + depreciation)
                + disturbance.investmentNoise
          , slope = q.investmentUtilisationSensitivity / normalCapacity
          , interestDrag =
              q.investmentProfitSensitivity
                * (loanRate * s.firmDebt / p - importLoss * exportDemand)
          }
    -- Firms bear the loss first. Relative to output it is this, less exports.
    importLoss = (importPrice - 1) * importShare / (1 - importShare)
    realCapacity =
      min
        (1.08 * normalCapacity * (1 - disturbance.capacityLoss))
        (0.995 * s.productivity * s.labourForce)
    realOutput = min realDemand realCapacity
    rationing = realOutput / realDemand
    workerConsumption = workerDesired * rationing
    ownerConsumption = ownerDesired * rationing
    realPurchases = desiredPurchases * rationing
    realExports = exportDemand * rationing
    spentAtHome = (realOutput - realExports) / (1 - importShare)
    realImports = importShare * spentAtHome
    realInvestment = spentAtHome - atHome * rationing
    nominalOutput = p * realOutput
    -- Wages and prices (§5.3).
    jobs = realOutput / s.productivity
    employmentRate = jobs / s.labourForce
    inflation =
      s.expectedInflation
        + log (wageShare / normalWageShare * (1 + disturbance.costPush))
        + q.openness * logExchangeRate
        + 0.5 * max 0 (realDemand / realCapacity - 1)
        + disturbance.pricingNoise
    wageGrowth =
      productivityGrowth
        + s.expectedInflation
        + 0.0015 * (1 / (1.01 - tightness) - 1 / (1.01 - normalEmployment))
        + 0.3 * log (normalWageShare / wageShare)
        + disturbance.wagePush
    -- Public jobs are left for better paid ones, but less readily than unemployment.
    tightness = employmentRate + 0.3 * guaranteedShare
    guaranteedShare =
      fiscal.jobGuarantee * max 0 (1 - employmentRate - frictionalUnemployment)
    -- Firms and banks (§5.4, §5.9).
    wageBill = s.wage * jobs
    loanInterest = loanRate * s.firmDebt
    termsOfTradeLoss = p * (importPrice - 1) * realImports
    grossProfit = nominalOutput - wageBill - termsOfTradeLoss
    firmProfit = grossProfit - loanInterest
    profitShare = firmProfit / nominalOutput
    debtServiceRatio = loanInterest / max 1e-6 grossProfit
    defaults =
      s.firmDebt
        * min
          0.2
          ( normalDefaultRate
              * exp
                ( q.defaultSensitivity
                    * (debtServiceRatio - cal.normalDebtService)
                )
          )
    firmDividend = cal.firmPayout * max 0 firmProfit
    speculativePayout =
      animalSpirits
        * q.speculation
        * max 0 (1 - (policy.capitalRequirement - normalCapitalAdequacy) / 0.06)
        -- Banks that are sure to be helped take more risks.
        * (1 + policy.emergencyLending)
        * (max 0 s.confidence + 1.5 * max 0 disturbance.exuberance)
        * nominalOutput
        * creditSupply
    -- Reserves and cash (§5.13).
    deposits = s.workerDeposits + s.ownerDeposits + s.foreignDeposits
    ownReserves = s.centralBankBonds + s.reserveMoney - s.ownerCash
    reserveCover = ownReserves / deposits
    emergencyLoans = max 0 (cal.reserveNeed * deposits - ownReserves)
    reserves = ownReserves + emergencyLoans
    liquidity =
      1
        - (1 - policy.emergencyLending)
          * clip (emergencyLoans / (cripplingShortage * deposits))
    emergencyRate = r + 0.01 + 0.1 * (1 - policy.emergencyLending)
    panic = 0.2 * clip ((0.045 - s.bankEquity / s.firmDebt) / 0.025)
    cashWithdrawals =
      4
        * ( min 0.8 (disturbance.flight + panic)
              * (s.ownerDeposits + s.ownerCash)
              - s.ownerCash
          )
    bankBonds = s.publicDebt - s.workerBonds - s.ownerBonds - s.centralBankBonds
    bankProfit =
      loanInterest
        + s.averageBondRate * bankBonds
        + reserveRate * reserves
        - emergencyRate * emergencyLoans
        - depositRate * (s.workerDeposits + s.ownerDeposits)
        -- Large investors from abroad earn what banks pay each other.
        - r * s.foreignDeposits
        - defaults
    bankDividend =
      max
        0
        ( bankProfit
            - nominalGrowth * s.bankEquity
            - (policy.capitalRequirement * s.firmDebt - s.bankEquity) / 2
        )
    capitalInjection =
      fiscal.bankSupport * max 0 (rescueRatio * s.firmDebt - s.bankEquity)
    stakeRepayment = bankDividend * min 1 (s.publicStake / (0.005 * s.firmDebt))
    -- Incomes and the budget (§5.5).
    reserveRate = policy.reserveRemuneration * r
    guaranteedJobs = guaranteedShare * s.labourForce
    guaranteeWages = guaranteedWage * s.wage * guaranteedJobs
    benefits =
      benefitRatio * s.wage * max 0 (s.labourForce - jobs - guaranteedJobs)
    interestTo savings bonds =
      depositRate * savings + s.averageBondRate * bonds
    workerIncome =
      wageBill
        + benefits
        + guaranteeWages
        + interestTo s.workerDeposits s.workerBonds
    ownerIncome =
      firmDividend
        + bankDividend
        - stakeRepayment
        + interestTo s.ownerDeposits s.ownerBonds
    workerNetIncome =
      (1 - fiscal.taxRate) * workerIncome + fiscal.workerRelief * nominalOutput
    ownerNetIncome =
      (1 - fiscal.taxRate) * ownerIncome + fiscal.ownerRelief * nominalOutput
    remittance =
      s.averageBondRate * s.centralBankBonds
        + emergencyRate * emergencyLoans
        + foreignInterest
        - reserveRate * reserves
    foreignInterest =
      (neutralRate + disturbance.foreignRate) * s.foreignReserves
    publicInterest = s.averageBondRate * s.publicDebt - remittance
    investmentGrants = fiscal.investmentSupport * p * realInvestment
    deficit =
      p * realPurchases
        + investmentGrants
        + benefits
        + guaranteeWages
        + (fiscal.workerRelief + fiscal.ownerRelief) * nominalOutput
        + publicInterest
        - fiscal.taxRate * (workerIncome + ownerIncome)
    debtIssue = deficit + capitalInjection - stakeRepayment
    -- Investors look at the debt, half of which does not count if the central bank holds
    -- it, at what it costs, and at where it is heading (§5.18).
    debtStrain = clip ((burden - 0.3) / 0.7)
    burden =
      ( excessDebt
          - 0.5 * (s.centralBankBonds - normalBondShare * s.publicDebt)
          + 5
            * ( publicInterest
                  - neutralRate * q.initialPublicDebt * p * normalOutput
              )
          + 4 * (deficit - nominalGrowth * s.publicDebt)
      )
        / (p * normalOutput)
    -- Portfolios (§5.5): shares, not amounts, adjust towards their targets.
    centralBankShare = s.centralBankBonds / s.publicDebt
    centralBankShareChange = min 0.9 policy.bondShareTarget - centralBankShare
    centralBankPurchases =
      centralBankShareChange * s.publicDebt + centralBankShare * debtIssue
    privateBonds = s.publicDebt - s.centralBankBonds
    privateIssue = debtIssue - centralBankPurchases
    wantedShare preference wealth =
      wealth
        -- A premium for risk does not make bonds more attractive.
        * max 0 (preference + (longRate - debtPremium - depositRate) - 0.025)
        / privateBonds
    workerWanted = wantedShare cal.workerBondPreference workerWealth
    ownerWanted = wantedShare cal.ownerBondPreference ownerWealth
    shrink = min 1 (0.95 / max 1e-9 (workerWanted + ownerWanted))
    purchases wanted held =
      0.5 * (wanted * shrink - share) * privateBonds + share * privateIssue
      where
        share = held / privateBonds
    workerBondPurchases = purchases workerWanted s.workerBonds
    ownerBondPurchases = purchases ownerWanted s.ownerBonds
    -- The balance of payments and the exchange rate (§5.14).
    currentAccount =
      p * (realExports - realImports)
        - termsOfTradeLoss
        + foreignInterest
        - r * s.foreignDeposits
    intervening
      | q.openness <= 0 = 0
      | policy.intervention >= 0 = policy.intervention * nominalOutput
      -- Nobody can sell what is not there.
      | otherwise =
          max (policy.intervention * nominalOutput) (-(4 * s.foreignReserves))
    foreignPurchases = nominalGrowth * s.foreignReserves + intervening
    exchangeRateGrowth =
      s.expectedInflation
        - inflationTarget
        + 2 * (wantedExchangeRate - logExchangeRate)
    wantedExchangeRate =
      -(2 * (realRateGap - disturbance.foreignRate))
        + 0.3 * (s.foreignDeposits - s.foreignReserves) / nominalOutput
        + 2 * intervening / nominalOutput
        + disturbance.outflow
        + distrust
        + 0.3 * q.doctrine.riskPremium * s.doubt
    distrust =
      q.currencyFragility
        * (0.2 * max 0 (0.5 - s.priceTrust) + 0.15 * depletion)
    -- Investors get nervous once less than half of the usual reserves are left.
    depletion
      | q.initialForeignReserves > 0 =
          max
            0
            ( 1
                - s.foreignReserves
                  / (0.5 * q.initialForeignReserves * nominalOutput)
            )
      | otherwise = 0
    trust =
      priceWeight * s.priceTrust
        + jobWeight * s.jobTrust
        + financeWeight * s.financeTrust

-- | How much prices, jobs and finance count in the overall trust (§5.7).
priceWeight, jobWeight, financeWeight :: Double
priceWeight = 0.5
jobWeight = 0.3
financeWeight = 0.2

derivative :: Params -> Calibration -> Inputs -> State Double -> State Double
derivative native cal inputs s =
  State
    { capital = f.realInvestment - depreciation * s.capital
    , productivity = productivityGrowth * s.productivity
    , labourForce = labourGrowth * s.labourForce
    , wage = f.wageGrowth * s.wage
    , priceLevel = f.inflation * s.priceLevel
    , firmDebt =
        s.priceLevel * f.realInvestment
          + f.firmDividend
          - f.firmProfit
          + f.speculativePayout
          - f.investmentGrants
          - f.defaults
    , bankEquity = f.bankProfit - f.bankDividend + f.capitalInjection
    , publicDebt = f.debtIssue
    , workerBonds = f.workerBondPurchases
    , ownerBonds = f.ownerBondPurchases
    , centralBankBonds = f.centralBankPurchases
    , workerDeposits =
        f.workerNetIncome
          - s.priceLevel * f.workerConsumption
          - f.workerBondPurchases
    , ownerDeposits =
        f.ownerNetIncome
          - s.priceLevel * f.ownerConsumption
          + f.speculativePayout
          - f.ownerBondPurchases
          - f.cashWithdrawals
    , ownerCash = f.cashWithdrawals
    , publicStake = f.capitalInjection - f.stakeRepayment
    , exchangeRate = f.exchangeRateGrowth * s.exchangeRate
    , foreignPrices = inflationTarget * s.foreignPrices
    , foreignReserves =
        f.foreignPurchases + f.exchangeRateGrowth * s.foreignReserves
    , reserveMoney = f.foreignPurchases
    , foreignDeposits = f.foreignPurchases - f.currentAccount
    , averageBondRate =
        (1 / 6 + max 0 (f.debtIssue / s.publicDebt))
          * (f.longRate - s.averageBondRate)
    , expectedPolicyRate =
        divided inputs.policy.policyRate (consensus (.rateAhead) inputs.outlook)
          - s.expectedPolicyRate
    , workerExpectedIncome = expecting f.workerNetIncome s.workerExpectedIncome
    , ownerExpectedIncome = expecting f.ownerNetIncome s.ownerExpectedIncome
    , foreseenTaxes =
        -- As fast as incomes, so that a payment and the taxes for it arrive together.
        expecting (f.deficit - nominalGrowth * s.publicDebt) s.foreseenTaxes
    , expectedInflation =
        0.5
          * ( divided
                ( anchor * inflationTarget
                    + (1 - anchor) * f.inflation
                    + suspicion
                )
                (consensus (.inflationAhead) inputs.outlook)
                - s.expectedInflation
            )
    , confidence = (mood - s.confidence) / q.confidenceLag
    , priceTrust =
        0.5 * (bell ((f.inflation - inflationTarget) / 0.02) - s.priceTrust)
    , jobTrust =
        0.5
          * ( bell (max 0 (normalEmployment - employed) / 0.04)
                - s.jobTrust
            )
    , financeTrust = 0.5 * (f.creditSupply - s.financeTrust)
    , financeUnrest = unrest financeDistress s.financeUnrest
    , priceUnrest = unrest priceDistress s.priceUnrest
    , jobUnrest = unrest jobDistress s.jobUnrest
    , doubt =
        0.5 * q.doctrine.riskPremium * f.debtStrain * (1.5 - f.trust)
          - 0.3 * (1 - f.debtStrain) * s.doubt
    }
  where
    -- Buying bonds that nobody else wants looks like printing money (§5.18).
    suspicion =
      0.2
        * q.doctrine.riskPremium
        * s.doubt
        * max 0 (s.centralBankBonds / s.publicDebt - normalBondShare)
    q = shaped inputs.habits native
    f = flows native cal inputs s
    employed = f.employmentRate + f.guaranteedShare
    expecting actual expected =
      2 * (actual - expected) + (realGrowth + s.expectedInflation) * expected
    anchor =
      0.3
        + 0.3
          * s.priceTrust
          * (1 - q.doctrine.foresight * (1 - inputs.independence))
    -- Some go by experience, the others by forecasts.
    divided experience forecast =
      experience + q.doctrine.foresight * (forecast - experience)
    mood =
      tanh
        ( q.confidenceProfitWeight
              * (f.profitShare - cal.normalProfitShare)
              / 0.03
            + q.confidenceUtilisationWeight
              * (f.realOutput * capitalRatio / s.capital - 1)
              / 0.03
            - q.confidenceDebtWeight
              * (f.debtServiceRatio - cal.normalDebtService)
              / 0.1
            + inputs.disturbance.exuberance
        )
    bell x = exp (-(x * x))
    -- Social unrest (§5.11).
    financeDistress = 1 - f.creditSupply
    priceDistress = clip ((abs f.inflation - 0.10) / 0.30)
    jobDistress = clip ((1 - employed - 0.15) / 0.15)
    recovery =
      0.25 * (1 - min 1 (financeDistress + priceDistress + jobDistress))
    unrest distress level =
      q.socialFragility * distress * (1.5 - f.trust) - recovery * level

-- | The wage in guaranteed jobs, relative to the usual one, and the unemployment that
-- comes from changing jobs, which no guarantee removes.
guaranteedWage, frictionalUnemployment :: Double
guaranteedWage = 0.6
frictionalUnemployment = 0.02

clip :: Double -> Double
clip = max 0 . min 1

-- | Below the first ratio the government steps in; at the second, lending stops.
rescueRatio, resolutionRatio :: Double
rescueRatio = 0.06
resolutionRatio = 0.02

{- | Resolve the banks once their capital no longer supports any lending (§5.9).

The owners' deposits absorb the loss, so the balance sheet still balances.
-}
resolveBanks :: State Double -> Maybe (State Double)
resolveBanks s
  | s.bankEquity > resolutionRatio * s.firmDebt = Nothing
  | otherwise =
      Just
        s
          { bankEquity = s.bankEquity + writeDown
          , ownerDeposits = s.ownerDeposits - writeDown
          , publicStake = 0
          , confidence = min (-0.5) s.confidence
          , financeTrust = 0.5 * s.financeTrust
          , financeUnrest = s.financeUnrest + 0.2
          }
  where
    writeDown =
      min (rescueRatio * s.firmDebt - s.bankEquity) (0.9 * s.ownerDeposits)
