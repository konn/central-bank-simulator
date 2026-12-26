module CentralBank.Web.PressSpec (test_press) where

import Data.Foldable (for_)
import Data.List (nub)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import CentralBank.Countries
import CentralBank.Disturbance (IncidentKind (..), still)
import CentralBank.Economy (Regime (..))
import CentralBank.Game
import CentralBank.Random (Seed (..))
import CentralBank.Report
import CentralBank.Survey (Precision (..))
import CentralBank.Web.Press
import CentralBank.Web.View.Words (pastime)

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
    , testCase "a crisis returns to the front page after fresher news" $ do
        calm <- quietReport
        let alarmed = News{time = 1, event = AlarmRaised Warning}
            harvest = News{time = 2, event = Happened RichHarvest}
            at t = calm{time = t, alarm = Warning} :: Report
        lead (at 2.1) [harvest, alarmed] @?= Newsworthy harvest
        lead (at 2.5) [harvest, alarmed] @?= Newsworthy alarmed
    , testCase "a shortage lasts until it ends" $ do
        calm <- quietReport
        let began = News{time = 1, event = ShortageBegan}
            ended = News{time = 3, event = ShortageEnded}
            at t = calm{time = t, alarm = Quiet} :: Report
        lead (at 2.9) [began] @?= Newsworthy began
        lead (at 3) [ended, began] @?= Newsworthy ended
        isPastime (lead (at 4) [ended, began])
    , testCase "in quiet times, every issue has another story" $ do
        calm <- quietReport
        let at t = calm{time = t, alarm = Quiet} :: Report
        isPastime (lead (at 0) [])
        assertBool "a new issue" (lead (at 0) [] /= lead (at 0.2) [])
        lead (at 0.01) [] @?= lead (at 0.02) []
    , testCase "no light story returns before all others have been told" $
        for_ [0, 5, 29, 30, 999999999] $ \seed -> do
          let stories = map (pastime seed) [-18 .. 12]
          length (nub stories) @?= length stories
    ]
  where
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
