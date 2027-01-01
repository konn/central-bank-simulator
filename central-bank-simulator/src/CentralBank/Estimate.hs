{- | What a country must be like if nothing but its published statistics is known
(docs/DESIGN.md §8.9).

The bare economy goes through the same policy, without any chance. After each report, what
was published takes the place of what was worked out. The rest, such as the capital and the
wages, follows from the equations.
-}
module CentralBank.Estimate (estimate, reconciled, undisturbed) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty

import CentralBank.Economy
import CentralBank.Economy.Dynamics hiding (PolicyInput (..))
import CentralBank.Economy.Dynamics qualified as Policy (PolicyInput (..))
import CentralBank.Economy.Params
import CentralBank.Economy.State (State (..))
import CentralBank.Report

-- | The latest instant, with the demand and the prices by chance that fit it.
estimate
  :: Params
  -> Calibration
  -> (Report -> (Policy.PolicyInput, Double))
  -- ^ The policy at that time, and the support for the banks.
  -> NonEmpty Report
  -- ^ In chronological order.
  -> Snapshot
estimate q cal policyAt (first :| later) =
  fitted q cal final (go opening first later)
  where
    final = NonEmpty.last (first :| later)
    opening =
      corrected q cal first 1 $
        snapshotAt q cal 0 False (inputsOf first) cal.initialState
    go x before = \case
      [] -> x
      r : rest ->
        let years = r.time - before.time
            steps = max 0 (round (years * fromIntegral stepsPerYear)) :: Int
            price = x.state.priceLevel * exp (r.inflation * years)
            passed = iterate (passing (inputsOf before)) x !! steps
         in go
              ( corrected q cal r price $
                  snapshotAt q cal 0 False (inputsOf r) passed.state
              )
              r
              rest
    passing inputs x = case snd
      (carryOn Unshakeable q cal inputs (founded 0 x.state)) of
      Alive _ _ s _ -> snapshotAt q cal 0 False inputs s
      Dead _ y -> y
    inputsOf r =
      undisturbed
        policy{Policy.policyRate = r.policyRate}
        FiscalInput
          { spendingShare = r.spendingShare
          , taxRate = r.taxRate
          , workerRelief = r.workerRelief
          , ownerRelief = r.ownerRelief
          , bankSupport
          , investmentSupport = r.investmentSupport
          , jobGuarantee = r.jobGuarantee
          }
      where
        (policy, bankSupport) = policyAt r

-- | Nothing happens, and nobody expects anything unusual.
undisturbed :: Policy.PolicyInput -> FiscalInput -> Inputs
undisturbed policy fiscal =
  Inputs
    { policy
    , fiscal
    , disturbance = calm
    , outlook = usualOutlook
    , markets = usualMarkets
    , independence = 1
    , habits = unshaped
    }

-- | Put what was published in the place of what was worked out.
corrected :: Params -> Calibration -> Report -> Double -> Snapshot -> Snapshot
corrected q cal r price x =
  again q cal x . shared . reconciled q cal x.inputs $
    old
      { priceLevel = price
      , wage = old.wage * price / old.priceLevel
      , publicDebt = debt
      , centralBankBonds = r.centralBankBondShare * debt
      , workerBonds = old.workerBonds * debt / old.publicDebt
      , ownerBonds = old.ownerBonds * debt / old.publicDebt
      , firmDebt = r.firmDebt * output
      , bankEquity = r.capitalAdequacy * r.firmDebt * output
      , publicStake = r.publicStake * output
      , foreignReserves = r.foreignReserves * output
      , exchangeRate = r.exchangeRate
      , averageBondRate =
          if r.publicDebt > 0
            then r.publicInterest / r.publicDebt
            else old.averageBondRate
      , priceTrust = r.trustInPrices / priceWeight
      , jobTrust = r.trustInJobs / jobWeight
      , financeTrust = r.trustInFinance / financeWeight
      , financeUnrest = r.unrestOverBanks
      , priceUnrest = r.unrestOverPrices
      , jobUnrest = r.unrestOverJobs
      , doubt = 1 - r.debtCredit
        -- Nobody publishes what people think, but it shows in what they do.
      , expectedInflation =
          old.expectedInflation + 0.5 * (r.inflation - x.flow.inflation)
      , confidence = old.confidence + 2 * (r.outputGap - outputGap x)
      }
  where
    old = x.state
    output =
      price
        * (1 + r.outputGap)
        * old.productivity
        * old.labourForce
        * normalEmployment
    debt = r.publicDebt * output
    -- The same wealth, divided as published.
    shared s =
      s
        { workerDeposits = workers
        , ownerDeposits = s.workerDeposits + s.ownerDeposits - workers
        }
      where
        workers = r.workerWealthShare * wealth - s.workerBonds
        wealth =
          s.workerDeposits
            + s.workerBonds
            + s.ownerDeposits
            + s.ownerBonds
            + s.ownerCash

{- | The same state, with as many deposits as the balance sheet of the banks needs
(docs/DESIGN.md §3).
-}
reconciled :: Params -> Calibration -> Inputs -> State Double -> State Double
reconciled q cal inputs s0 = iterate balanced s0 !! 6
  where
    balanced s =
      s{ownerDeposits = s.ownerDeposits + missing}
      where
        x = snapshotAt q cal 0 False inputs s
        missing = balanceSheetError x * x.flow.nominalOutput

-- | The snapshot after a change of the state.
again :: Params -> Calibration -> Snapshot -> State Double -> Snapshot
again q cal x = snapshotAt q cal 0 x.banksResolved x.inputs

{- | Let chance account for the rest of the difference to the published unemployment and
inflation, as far as it can: by Newton's method in two dimensions.
-}
fitted :: Params -> Calibration -> Report -> Snapshot -> Snapshot
fitted q cal r x = with (iterate improve (0, 0) !! 8)
  where
    with (demand, prices) =
      again
        q
        cal
        x
          { inputs =
              x.inputs
                { disturbance =
                    calm{consumptionNoise = demand, pricingNoise = prices}
                }
          }
        x.state
    misses at =
      (unemployment y - r.unemployment, y.flow.inflation - r.inflation)
      where
        y = with at
    improve at@(a, b)
      | abs determinant < 1e-9 = at
      | otherwise =
          ( within 0.03 (a - (e * d22 - f * d12) / determinant)
          , within 0.015 (b - (f * d11 - e * d21) / determinant)
          )
      where
        (e, f) = misses at
        (e1, f1) = misses (a + h, b)
        (e2, f2) = misses (a, b + h)
        (d11, d21) = ((e1 - e) / h, (f1 - f) / h)
        (d12, d22) = ((e2 - e) / h, (f2 - f) / h)
        determinant = d11 * d22 - d12 * d21
        h = 1e-4
    -- Three times the usual deviation.
    within limit = max (-limit) . min limit
