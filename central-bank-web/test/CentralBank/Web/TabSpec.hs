module CentralBank.Web.TabSpec (test_tab) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import CentralBank.Countries
import CentralBank.Disturbance (still)
import CentralBank.Economy (Regime (..))
import CentralBank.Game
import CentralBank.Random (Seed (..))
import CentralBank.Report (Alarm (..), Report (..))
import CentralBank.Survey (Precision (..))
import CentralBank.Web.Briefing (Verdict (..))
import CentralBank.Web.Statistic
import CentralBank.Web.Tab

test_tab :: TestTree
test_tab =
  testGroup
    "CentralBank.Web.Tab"
    [ testCase "a calm country marks no tab" $ do
        x <- calmReport
        marked 0 x @?= []
    , testCase "each problem marks the tab that shows it" $ do
        x <- calmReport
        marked 0 x{inflation = 0.08} @?= [(Activity, Alarming)]
        marked 0 x{capitalAdequacy = 0.085} @?= [(Money, Notable)]
        marked 0 x{sharePrices = 1.6} @?= [(Assets, Notable)]
        marked 0 x{landPrices = 1.8} @?= [(Assets, Alarming)]
        marked 0 x{exchangeRate = 1.2} @?= [(Abroad, Notable)]
        marked 0 x{alarm = Emergency} @?= [(People, Alarming)]
        marked 0 x{debtAlarm = Warning} @?= [(Money, Notable)]
        marked 0 x{creditSupply = 0.8} @?= [(Details, Notable)]
        marked 0 x{emergencyLoans = 0.1} @?= [(Details, Alarming)]
        marked 1 x{emergencyLoans = 0.1} @?= []
    , testCase "each problem is blamed on its own figure" $ do
        x <- calmReport
        let blamed y =
              [(s, v) | s <- [minBound ..], let v = concernAbout y s, v /= Normal]
        blamed x @?= []
        blamed x{sharePrices = 2.4} @?= [(SharePrices, Alarming)]
        blamed x{landPrices = 1.65} @?= [(LandPrices, Notable)]
        blamed x{alarm = Warning, debtAlarm = Emergency}
          @?= [(DebtCredit, Alarming), (Stability, Notable)]
    , testCase "only countries that trade have a tab for the world abroad" $
        filter (`notElem` tabsFor False) (tabsFor True) @?= [Abroad]
    ]
  where
    marked lending x =
      [(t, v) | t <- tabsFor True, let v = concern lending x t, v /= Normal]

-- | Nothing is left to chance here, not even relief by the government.
calmReport :: IO Report
calmReport =
  either (assertFailure . show) (pure . latestReport) $
    begin
      ( Setup
          (trading (sandbox Ordinary WholeGovernment still Unshakeable))
          (Seed 0)
          Endless
          Exact
      )
