module CentralBank.Web.ModelSpec (test_model) where

import Data.Maybe (isJust, isNothing)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

import CentralBank.Countries
import CentralBank.Economy (Regime (..))
import CentralBank.Game
import CentralBank.Report (Report (..))
import CentralBank.Web.Dial
import CentralBank.Web.Model

test_model :: TestTree
test_model =
  testGroup
    "CentralBank.Web.Model"
    [ testCase "the clock runs only between meetings" $ do
        let opened = after [Start] initial
        assertBool "stopped in the first meeting" (isNothing (nextBeat opened))
        let running = after [Conclude] opened
        assertBool "running" (isJust (nextBeat running))
        let stopped = untilStopped running
        assertBool "stopped again" (isNothing (nextBeat stopped))
        withSession stopped \s -> do
          phase s.game @?= InMeeting Regular
          (latestReport s.game).time @?= 1 / 8
    , testCase "beats of a clock that was reset are ignored" $ do
        let running = after [Start, Conclude] initial
        case nextBeat running of
          Nothing -> assertFailure "the clock should run"
          Just (_, stale) -> do
            let faster = after [SetSpeed Fast] running
            assertBool "ignored" (after [stale] faster == faster)
            assertBool "each beat counts once" (after [stale, stale] running == after [stale] running)
    , testCase "a decision applies only when the meeting is concluded" $ do
        let drafted = after [Start, Turn PolicyRate 5] initial
        withSession drafted \s -> do
          reading PolicyRate s.draft @?= 5
          reading PolicyRate (inForce s.game) @?= 3
        withSession (after [Conclude] drafted) \s ->
          reading PolicyRate (inForce s.game) @?= 5
    , testCase "dials are locked while time runs" $ do
        let running = after [Start, Conclude] initial
        assertBool "locked" (after [Turn PolicyRate 5] running == running)
    , testCase "regular meetings can be passed without changes" $ do
        let running = after [Start, Turn PolicyRate 4, Conclude, SkipMeetings True] initial
        withSession (iterate tick running !! 96) \s -> do
          assertBool "still running" (phase s.game == Underway)
          reading PolicyRate (inForce s.game) @?= 4
          (latestReport s.game).time @?= 2
    , testCase "an austere government cannot be combined with full powers" $
        (after [ChooseCountry Austere, ChooseMandate WholeGovernment] initial).choice.country @?= Ordinary
    , testCase "starting again repeats the same history" $ do
        let seeded = after [ChooseSeed 7, ChooseRegime Overthrowable, Start] initial
            passing = after [Conclude, SkipMeetings True]
            first = iterate tick (passing seeded) !! 60
            again = iterate tick (passing (after [Start] first)) !! 60
        withSession first \a ->
          withSession again \b -> history a.game @?= history b.game
    ]

after :: [Message] -> Model -> Model
after messages model = foldl' (flip respond) model messages

tick :: Model -> Model
tick model = maybe model (\(_, beat) -> respond beat model) (nextBeat model)

untilStopped :: Model -> Model
untilStopped = until (isNothing . nextBeat) tick

withSession :: Model -> (Session -> Assertion) -> Assertion
withSession model f = case model.screen of
  Playing s -> f s
  Choosing _ -> assertFailure "no game has been started"
