module CentralBank.Web.BriefingSpec (test_briefing) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import CentralBank.Council (Band (..), Claim (..), Demand (..), bookRate)
import CentralBank.Countries
import CentralBank.Disturbance (Incident (..), IncidentKind (..), still)
import CentralBank.Economy (Outcome (..), Regime (..))
import CentralBank.Economy.Dynamics (FiscalInput (..), neutralPolicy)
import CentralBank.Economy.Dynamics qualified as Dynamics
import CentralBank.Game hiding (Memory (..))
import CentralBank.Random (Seed (..))
import CentralBank.Report (Alarm (..), Report (..), publish)
import CentralBank.Scenarios (conventional)
import CentralBank.Simulation (Action (..), Scenario (..), play, silent, steady)
import CentralBank.Survey (Precision (..))
import CentralBank.Web.Briefing
import CentralBank.Web.Dial
import CentralBank.Web.Statistic

test_briefing :: TestTree
test_briefing =
  testGroup
    "CentralBank.Web.Briefing"
    [ testCase "an undisturbed ordinary country needs nothing" $ do
        x <- calmReport
        map (.verdict) (findings x) @?= replicate 4 Normal
        told [] (atRate 3) x @?= Wait
    , testCase "a weak currency and empty reserves are reported" $ do
        x <- calmReport
        let judged rate reserves =
              map
                (\f -> (f.verdict, f.side))
                (foreignFindings x{exchangeRate = rate, foreignReserves = reserves})
        map fst (judged 1 0.15) @?= [Normal, Normal]
        judged 1.2 0.06 @?= [(Notable, Above), (Notable, Below)]
        judged 2 0.01 @?= [(Alarming, Above), (Alarming, Below)]
        map fst (judged 0.8 0.4) @?= [Notable, Normal]
    , testCase "strange prices of shares and land are explained, the dear ones first" $ do
        x <- calmReport
        let swings shares land =
              [ (side, fmap (\f -> (f.statistic, f.verdict)) found)
              | (side, found) <- marketSwings x{sharePrices = shares, landPrices = land}
              ]
        swings 1.4 1.2 @?= []
        swings 2.4 1.65
          @?= [(Above, (SharePrices, Alarming) :| [(LandPrices, Notable)])]
        swings 0.5 1.4
          @?= [ (Above, (LandPrices, Notable) :| [])
              , (Below, (SharePrices, Notable) :| [])
              ]
        map heavyDebts [x, x{firmDebt = 1.2}] @?= [False, True]
    , testCase "the advice weighs prices against jobs" $ do
        x <- calmReport
        told [] (atRate 3) x{inflation = 0.04} @?= Tighten
        told [] (atRate 6.5) x{inflation = 0.04} @?= Enough
        told [] (atRate 8) x{inflation = 0.04} @?= Overdone
        told [] (atRate 8) x @?= Apart
        told [] (atRate 1) x{inflation = 0.01} @?= Enough
        told [] (atRate 0) x{inflation = 0.01} @?= Overdone
        told [] (atRate 3) x{inflation = 0.04, firmDebt = 1.6} @?= TightenGently
        told [] (atRate 3) x{unemployment = 0.1} @?= Ease
        told [] (atRate 3) x{inflation = 0.04, unemployment = 0.1} @?= Torn
    , testCase "the advice never contradicts the guide that is shown next to it" $ do
        x <- calmReport
        sequence_
          [ assertBool (show (debatable, inflation, unemployment, rate, advice)) $ case advice of
              Tighten -> below > 0
              TightenGently -> below > 0
              Ease -> above > 0
              EaseOtherwise _ -> below <= 0.25
              Wait -> max below above <= 1 + 1e-9
              Apart -> max below above > 1 - 1e-9
              Torn -> not debatable || max below above <= 0.25 + 1e-9
              Outside -> debatable && max below above > 0.25 - 1e-9
              Enough -> max below above <= 1 + 1e-9
              Overdone -> max below above > 1 - 1e-9
          | debatable <- [False, True]
          , inflation <- [-0.04, -0.035 .. 0.12] <> [0.2, 0.4]
          , unemployment <- [0.01, 0.02 .. 0.15]
          , rate <- [-2, -1.5 .. 20]
          , let y = x{inflation, unemployment}
                guide = guideRates debatable y
                below = 100 * guide.lower - rate
                above = rate - 100 * guide.upper
                advice = advise [] (textbookRates debatable y) (atRate rate) y
          ]
    , testCase "the guide is a rate that the player can set" $ do
        x <- calmReport
        let soaring = x{inflation = 0.25}
            slump = x{inflation = 0, unemployment = 0.2}
        assertBool "beyond" ((textbookRates False soaring).lower > 0.3 && (textbookRates False slump).upper < -0.1)
        [guideRates debatable y | debatable <- [False, True], y <- [soaring, slump]]
          @?= concat (replicate 2 [Band 0.2 0.2, Band (-0.02) (-0.02)])
        guideRates True x @?= textbookRates True x
        told [] (atRate 10) soaring @?= Tighten
        told [] (atRate 20) soaring @?= Enough
    , testCase "the staff judges demands by the policy rate, and names the way out" $ do
        x <- calmReport
        let judged claim before level rate y =
              (\c -> (c.suspicion, c.curable))
                <$> counsel (textbookRates False y) Nothing (asking claim before level) neutralPolicy{Dynamics.policyRate = rate}
            slump = x{inflation = 0.02, unemployment = 0.06}
        -- The guide is near 2%, so that a rate of 4.25% is already too tight.
        judged FewerBonds 0.25 0.2 0.0425 slump @?= Just (Servile, True)
        judged FewerBonds 0.25 0.2 0.02 slump @?= Just (Harmless, False)
        judged MoreBonds 0.25 0.35 0.0425 slump @?= Just (Harmless, False)
        judged LowerRate 0.0425 0.0225 0.0425 slump @?= Just (Harmless, False)
        judged HigherRate 0.0425 0.05 0.0425 slump @?= Just (Servile, False)
        judged StricterBanks 0.1 0.12 0.0425 slump @?= Nothing
        -- No rate is low enough here.
        judged FewerBonds 0.25 0.2 0 x{inflation = 0, unemployment = 0.12}
          @?= Just (Servile, False)
    , testCase "whatever some economist recommends is within the guide, and does no harm" $ do
        x <- calmReport
        let y = x{inflation = 0.047, unemployment = 0.068}
            guide = textbookRates True y
            basisPoints r = round (10000 * r) :: Int
            suspected claim before level rate =
              (.suspicion) <$> counsel guide Nothing (asking claim before level) neutralPolicy{Dynamics.policyRate = rate}
        (basisPoints guide.lower, basisPoints guide.upper) @?= (295, 800)
        map lean [y, x, x{unemployment = 0.03}] @?= [PricesHigh, Agreed, PricesLow]
        suspected LowerRate 0.05 0.03 0.05 @?= Just Harmless
        suspected LowerRate 0.03 0.01 0.03 @?= Just Servile
        map (\rate -> advise [] guide (atRate rate) y) [1, 4, 10] @?= [Outside, Torn, Outside]
    , testCase "the staff warns of an argument if a policy can be defended, but looks odd" $ do
        x <- calmReport
        let y = x{inflation = 0.047, unemployment = 0.068}
            guide = textbookRates True y
            book = bookRate y.inflation y.unemployment
            suspected talked level rate =
              (.suspicion) <$> counsel guide talked (asking LowerRate 0.05 level){rateBefore = 0.05, gapBefore = 0.05 - book} neutralPolicy{Dynamics.policyRate = rate}
        suspected (Just book) 0.03 0.05 @?= Just Divisive
        suspected Nothing 0.03 0.05 @?= Just Harmless
        suspected (Just book) 0.048 0.05 @?= Just Harmless
        suspected (Just book) 0.01 0.05 @?= Just Servile
    , testCase "without room for rate cuts, only means that are left are named" $ do
        slump <- (\x -> x{unemployment = 0.1}) <$> calmReport
        let alone = dialsFor True CentralBankOnly
            most = turn BondHoldings 90 (turn ForeignExchange 5 (atRate 0))
        told alone (atRate 0) slump
          @?= EaseOtherwise [ForeignExchange, PolicyRate, CapitalRule, BondHoldings]
        told (dialsFor False WholeGovernment) (atRate 0) slump
          @?= EaseOtherwise [Spending, PolicyRate, CapitalRule, BondHoldings]
        told alone most slump @?= EaseOtherwise [PolicyRate, CapitalRule]
        told alone most slump{capitalAdequacy = 0.08} @?= EaseOtherwise []
        told alone (turn CapitalRule 8 (turn PolicyRate (-2) most)) slump @?= EaseOtherwise []
        told alone (atRate 0) slump{exchangeRate = 1.3}
          @?= EaseOtherwise [PolicyRate, CapitalRule, BondHoldings]
    , testCase "negative rates are blamed once the banks weaken" $ do
        x <- calmReport
        map marginsSqueezed [x, x{policyRate = -0.01}, x{capitalAdequacy = 0.08}, x{policyRate = -0.01, capitalAdequacy = 0.08}]
          @?= [False, False, False, True]
    , testCase "a shortage of reserves is as serious as the loans it holds back" $ do
        x <- calmReport
        let strain lending loans = reserveStrain lending x{emergencyLoans = loans}
        strain 0 0 @?= Nothing
        strain 0 0.01 @?= Just Slight
        strain 0 0.03 @?= Just Severe
        strain 0.3 0.1 @?= Just Severe
        map (strain 1) [0.01, 0.1, 0.5] @?= replicate 3 (Just Supported)
    , testCase "the loans held back are those of the simulation while capital is sound" $ do
        let rumour = Incident{kind = BankRumour, begins = 0.5, severity = 1.4}
        outcomes <-
          either (assertFailure . show) pure $
            play conventional{incidents = [rumour]} (Seed 0) steady 1.5
        let run = [publish x | Running x <- outcomes]
            strained = filter ((== Just Severe) . reserveStrain 0) run
        assertBool "nothing was held back" (not (null strained))
        sequence_
          [ assertBool (show (x.time, heldBack 0 x, x.creditSupply)) $
              abs (1 - x.creditSupply - heldBack 0 x) < 1e-6
          | x <- strained
          , x.capitalAdequacy > 0.08
          ]
    , testCase "what erodes stability shows within a month" $ do
        x <- calmReport
        let run f = map f [4, 3 .. 1] <> [x]
            growing n = x{unrestOverPrices = 0.01 * n, unrestOverJobs = 0.2}
            fading n = x{unrestOverBanks = 0.3 - 0.01 * n}
            seen xs = case xs of
              newest : earlier -> fst (stirring (newest :| earlier))
              [] -> []
        seen [x] @?= []
        seen (run fading <> [x{unrestOverBanks = 0.3}]) @?= [UnrestOverBanks]
        seen (map growing [9, 8 .. 1]) @?= [UnrestOverPrices]
        seen (map fading [9, 8 .. 1]) @?= []
    , testCase "stability is what unrest leaves, and never negative" $ do
        x <- calmReport
        let shaken = x{unrestOverBanks = 0.25, unrestOverJobs = 0.25}
        map (measure Stability) [x, shaken, shaken{unrestOverPrices = 0.75}] @?= [100, 50, 0]
        snd (stirring (shaken :| [x])) @?= -50
    , testCase "the record covers the period asked for, and nothing before" $ do
        x <- calmReport
        let y = x{inflation = 0.04, alarm = Warning, time = 2}
            r = recordSince 1 (y :| [x{inflation = 0.02, time = 1}, x{inflation = 0.5, time = 0}])
        (round (10 * r.averageInflation), r.before.time, r.after.time, r.tenseYears) @?= (30 :: Int, 1, 2, 1 / 48)
    ]

-- | The advice as it is without any dispute among economists.
told :: [Dial] -> Action -> Report -> Advice
told dials action x = advise dials (textbookRates False x) action x

atRate :: Double -> Action
atRate rate =
  turn
    PolicyRate
    rate
    Action
      { policy = neutralPolicy
      , wishes = FiscalInput 0.2 0.25 0 0 1 0 0
      , appeal = silent
      }

-- | Nothing is left to chance here, not even relief by the government.
calmReport :: IO Report
calmReport =
  either (assertFailure . show) (pure . latestReport) $
    begin
      ( Setup
          (sandbox Ordinary WholeGovernment still Unshakeable)
          (Seed 0)
          Endless
          Exact
      )

asking :: Claim -> Double -> Double -> Demand
asking claim before level =
  Demand
    { claim
    , before
    , level
    , weight = 1
    , since = 0
    , due = 48
    , promised = False
    , instants = 0
    , totalSetting = 0
    , totalExcess = 0
    , rateBefore = 0
    , gapBefore = 0
    , totalRate = 0
    , totalGap = 0
    , totalTilt = 0
    }
