module CentralBank.Web.PressSpec (test_press) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import CentralBank.Bubble (Craze (..), Fad (..))
import CentralBank.Countries
import CentralBank.Disturbance (IncidentKind (..), still)
import CentralBank.Economy (Collapse (..), Regime (..), Upheaval (..))
import CentralBank.Game
import CentralBank.Random (Seed (..))
import CentralBank.Report
import CentralBank.Survey (Precision (..))
import CentralBank.Wages (Stage (..))
import CentralBank.Web.Press (Lead (..))
import CentralBank.Web.Press qualified as Press

test_press :: TestTree
test_press =
  testGroup
    "CentralBank.Web.Press"
    [ testCase "a crisis stays on the front page until it is over" $ do
        calm <- quietReport
        let alarmed = News{time = 1, event = AlarmRaised Warning}
            at t alarm = calm{time = t, alarm} :: Report
        lead (at 3 Warning) [alarmed] @?= Newsworthy alarmed
        lead (at 3 Emergency) [alarmed] @?= Newsworthy alarmed
        isPastime (lead (at 3 Quiet) [alarmed])
    , testCase "doubt about public debt stays on the front page until it fades" $ do
        calm <- quietReport
        let doubted = News{time = 1, event = DebtDoubted Warning}
            at debtAlarm = calm{time = 3, alarm = Quiet, debtAlarm} :: Report
        lead (at Warning) [doubted] @?= Newsworthy doubted
        isPastime (lead (at Quiet) [doubted])
    , testCase "a crisis returns to the front page after fresher news" $ do
        calm <- quietReport
        let alarmed = News{time = 1, event = AlarmRaised Warning}
            harvest = News{time = 2, event = Happened RichHarvest}
            at t = calm{time = t, alarm = Warning} :: Report
        lead (at 2.1) [harvest, alarmed] @?= Newsworthy harvest
        lead (at 2.5) [harvest, alarmed] @?= Newsworthy alarmed
    , testCase "a disaster is old news after some months" $ do
        calm <- quietReport
        let crash = News{time = 1, event = Happened MarketCrash}
            at t = calm{time = t, alarm = Quiet} :: Report
        lead (at 1.1) [crash] @?= Newsworthy crash
        isPastime (lead (at 1.5) [crash])
    , testCase "a shortage lasts until it ends" $ do
        calm <- quietReport
        let began = News{time = 1, event = ShortageBegan}
            ended = News{time = 3, event = ShortageEnded}
            at t = calm{time = t, alarm = Quiet} :: Report
        lead (at 2.9) [began] @?= Newsworthy began
        lead (at 3) [ended, began] @?= Newsworthy ended
        isPastime (lead (at 4) [ended, began])
    , testCase "empty reserves are news while the currency is weak" $ do
        calm <- quietReport
        let empty = News{time = 1, event = ForeignReservesRanLow}
            at reserves rate =
              calm
                { time = 3
                , alarm = Quiet
                , foreignReserves = reserves
                , exchangeRate = rate
                }
                :: Report
        lead (at 0.01 1.5) [empty] @?= Newsworthy empty
        isPastime (lead (at 0.1 1.5) [empty])
        isPastime (lead (at 0.01 1) [empty])
    , testCase "a growing bubble leaves the front page between its headlines" $ do
        calm <- quietReport
        let rave t craze = News{time = t, event = Raving (Fad 1) craze}
            at t alarm = calm{time = t, alarm} :: Report
            alarmed = News{time = 0.5, event = AlarmRaised Warning}
        lead (at 1.1 Quiet) [rave 1 (Overheated 1)] @?= Newsworthy (rave 1 (Overheated 1))
        isPastime (lead (at 1.2 Quiet) [rave 1 (Overheated 1)])
        isPastime (lead (at 1.5 Quiet) [rave 1 Began])
        lead (at 1.5 Warning) [rave 1 Began, alarmed] @?= Newsworthy alarmed
        lead (at 2.3 Quiet) [rave 2 Burst, rave 1 Began] @?= Newsworthy (rave 2 Burst)
        isPastime (lead (at 4 Quiet) [rave 2 Burst, rave 1 Began])
    , testCase "a mere fad is soon forgotten, and never displaces a crisis" $ do
        calm <- quietReport
        let fad = News{time = 1, event = Raving (Fad 1) Trending}
            alarmed = News{time = 0.5, event = AlarmRaised Warning}
            at t alarm = calm{time = t, alarm} :: Report
        lead (at 1.1 Quiet) [fad, alarmed] @?= Newsworthy fad
        lead (at 1.1 Warning) [fad, alarmed] @?= Newsworthy alarmed
        isPastime (lead (at 1.5 Quiet) [fad])
    , testCase "a sign of wage demands never displaces a crisis, but a spreading wave does for a while" $ do
        calm <- quietReport
        let rally stage = News{time = 1, event = Rallied stage}
            alarmed = News{time = 0.5, event = AlarmRaised Warning}
            at t alarm = calm{time = t, alarm} :: Report
        lead (at 1.1 Quiet) [rally Stirring] @?= Newsworthy (rally Stirring)
        lead (at 1.1 Warning) [rally Stirring, alarmed] @?= Newsworthy alarmed
        lead (at 1.1 Warning) [rally Spreading, alarmed] @?= Newsworthy (rally Spreading)
        isPastime (lead (at 1.5 Quiet) [rally Raging])
    , testCase "nothing displaces the end of a governor" $ do
        calm <- quietReport
        let alarmed = News{time = 3, event = AlarmRaised Emergency}
            now = calm{time = 3, alarm = Emergency} :: Report
            coup = Defeated (Overthrown Coup)
        Press.lead (Just coup) now [alarmed] @?= Final 3 coup
    , testCase "in quiet times, every issue has another story" $ do
        calm <- quietReport
        let at t = calm{time = t, alarm = Quiet} :: Report
        isPastime (lead (at 0) [])
        assertBool "a new issue" (lead (at 0) [] /= lead (at 0.2) [])
        lead (at 0.01) [] @?= lead (at 0.02) []
    ]
  where
    -- While the player is in office.
    lead = Press.lead Nothing
    isPastime = \case
      Pastime _ _ -> pure ()
      other -> assertFailure (show other)

quietReport :: IO Report
quietReport =
  either (assertFailure . show) (pure . latestReport) $
    begin
      ( Setup
          (sandbox Ordinary CentralBankOnly still Unshakeable)
          (Seed 0)
          Endless
          Exact
      )
