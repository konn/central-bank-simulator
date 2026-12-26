module CentralBank.Web.BriefingSpec (test_briefing) where

import Data.List.NonEmpty (NonEmpty (..))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import CentralBank.Countries
import CentralBank.Disturbance (still)
import CentralBank.Economy (Regime (..))
import CentralBank.Game
import CentralBank.Random (Seed (..))
import CentralBank.Report (Alarm (..), Report (..))
import CentralBank.Survey (Precision (..))
import CentralBank.Web.Briefing
import CentralBank.Web.Statistic

test_briefing :: TestTree
test_briefing =
  testGroup
    "CentralBank.Web.Briefing"
    [ testCase "an undisturbed ordinary country needs nothing" $ do
        x <- calmReport
        map (.verdict) (findings x) @?= replicate 4 Normal
        advise x 3 @?= Wait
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
    , testCase "the advice weighs prices against jobs" $ do
        x <- calmReport
        advise x{inflation = 0.04} 3 @?= Tighten
        advise x{inflation = 0.04, firmDebt = 1.6} 3 @?= TightenGently
        advise x{unemployment = 0.1} 3 @?= Ease
        advise x{unemployment = 0.1} 0 @?= EaseWithBonds
        advise x{inflation = 0.04, unemployment = 0.1} 3 @?= Torn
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

calmReport :: IO Report
calmReport =
  either (assertFailure . show) (pure . latestReport) $
    begin
      ( Setup
          (sandbox Ordinary CentralBankOnly still Unshakeable)
          (Seed 0)
          Endless
          Exact
      )
