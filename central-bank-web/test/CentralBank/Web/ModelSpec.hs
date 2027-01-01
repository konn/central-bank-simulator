module CentralBank.Web.ModelSpec (test_model) where

import Data.Foldable (for_)
import Data.Maybe (isJust, isNothing)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertBool, assertFailure, testCase, (@?=))

import CentralBank.Assignments
import CentralBank.Council (Demand (..), Relations (..))
import CentralBank.Countries
import CentralBank.Disturbance (Volatility (..))
import CentralBank.Economy (Regime (..))
import CentralBank.Economy.Params (Params (..), leaning)
import CentralBank.Game
import CentralBank.Random (Seed (..))
import CentralBank.Report (Report (..))
import CentralBank.Simulation (Scenario (..))
import CentralBank.Survey (Precision (..))
import CentralBank.Web.Archive
  ( Details (..)
  , Entry (..)
  , Summary (..)
  , detailsOf
  )
import CentralBank.Web.Choice qualified as Choice
import CentralBank.Web.Dial
import CentralBank.Web.Model
import CentralBank.Web.Tab hiding (Details)

test_model :: TestTree
test_model =
  testGroup
    "CentralBank.Web.Model"
    [ testCase "the clock runs only between meetings" $ do
        let opened = after [quiet, Start, SetCadence EveryMeeting] initial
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
    , testCase "the chosen tab stays until the country no longer has it" $ do
        let chosen = after [quiet, Start, ShowTab Abroad] initial
            tabOf m = case m.screen of
              Playing s -> Just s.tab
              _ -> Nothing
        tabOf (after [Start] initial) @?= Just Activity
        tabOf (untilStopped (after [Conclude] chosen)) @?= Just Abroad
        tabOf (after [Start] chosen) @?= Just Abroad
        tabOf (after [Start] chosen{choice = (chosen.choice){trading = False}}) @?= Just Activity
    , testCase "a small screen turns to the meeting when a decision is due, and back" $ do
        let paneOf m = case m.screen of
              Playing s -> Just s.pane
              _ -> Nothing
            opened = after [quiet, Start, ShowTab Money] initial
            charting = after [ShowPane Charting, ShowPane Deciding, Conclude] opened
        paneOf opened @?= Just Deciding
        paneOf (after [Conclude] opened) @?= Just Reading
        paneOf charting @?= Just Charting
        paneOf (untilStopped charting) @?= Just Deciding
        paneOf (after [Conclude] (untilStopped charting)) @?= Just Charting
        paneOf (after [ShowPane Reading, CallMeeting] charting) @?= Just Deciding
    , testCase "a game is kept once something was decided, and can be resumed" $ do
        let opened = after [quiet, Start, Filed "7"] initial
            decided = after [Rename "長期政権", Turn PolicyRate 4, Conclude] opened
            running = foldl' (\m _ -> tick m) decided [1 .. 3 :: Int]
        assertBool "nothing to keep yet" (isNothing (filing (Filed "7") opened))
        case filing CallMeeting running of
          Just Filing{key, summary, details = Just details, unfinished} -> do
            (key, summary.title, unfinished) @?= ("7", "長期政権", True)
            let entry = Entry{key, updated = "", summary}
                back = after [Recalled [entry] (Just (entry, details))] initial
            assertBool "time stands still" (isNothing (nextBeat back))
            withSession back \s -> do
              (s.file, s.label) @?= (Just "7", "長期政権")
              phase s.game @?= InMeeting Extraordinary
              withSession running \r ->
                (detailsOf back.choice s.game).reports @?= (detailsOf back.choice r.game).reports
              reading PolicyRate s.draft @?= 4
            let reviewed = after [Opened entry details] initial{archive = [entry]}
            withSession (after [Resume] reviewed) \s ->
              s.file @?= Just "7"
            withSession (after [Start] reviewed) \s -> s.file @?= Nothing
            assertBool "erased" (null (after [Erase] reviewed).archive)
          _ -> assertFailure "the game should be kept"
    , testCase "the player learns once that the state of the country is a guess" $ do
        let running = after [quiet, Start, Filed "7", Turn PolicyRate 4, Conclude, CallMeeting] initial
            rebuiltIn m = case m.screen of
              Playing s -> Just s.rebuilt
              _ -> Nothing
        case filing CallMeeting running of
          Just Filing{key, summary, details = Just Details{..}} -> do
            let back d = after [Recalled [] (Just (Entry{key, updated = "", summary}, d))] initial
                guessed = back Details{state = Nothing, reports = fmap (\x -> x{inflation = x.inflation + 0.01}) reports, ..}
            rebuiltIn (back Details{..}) @?= Just False
            rebuiltIn guessed @?= Just True
            rebuiltIn (after [Conclude] guessed) @?= Just False
            -- From then on, it is like any other game.
            case filing Conclude (after [Conclude] guessed) of
              Just Filing{details = Just later} -> rebuiltIn (back later) @?= Just False
              _ -> assertFailure "the game should be kept"
          _ -> assertFailure "the game should be kept"
    , testCase "a name given before the game belongs to this game only" $ do
        let labelled m = case m.screen of
              Playing s -> Just s.label
              _ -> Nothing
            begun = after [quiet, Rename "長期政権", Start, Filed "7", Conclude] initial
        labelled begun @?= Just "長期政権"
        fmap (.summary.title) (filing Conclude begun) @?= Just "長期政権"
        labelled (after [Start] begun) @?= Just ""
        labelled (after [Leave, Start] begun) @?= Just ""
    , testCase "time stands still while the player writes a name" $ do
        let running = after [quiet, Start, Conclude] initial
            writing = after [Write True, Rename "長"] running
        assertBool "stopped" (isNothing (nextBeat writing))
        case nextBeat running of
          Just (_, stale) -> assertBool "stale beats are void" (after [stale] writing == writing)
          Nothing -> assertFailure "the clock should run"
        assertBool "runs again" (isJust (nextBeat (after [Write False] writing)))
        -- Some phones leave the field active when a button is touched.
        assertBool "runs after a decision" (isJust (nextBeat (after [CallMeeting, Write True, Conclude] running)))
    , testCase "an older game is played again as it was, but a new one is not" $ do
        let opened = after [quiet, Start, Filed "7", Conclude] initial
            sparing m = case m.screen of
              Playing s
                | world.honeymoon == world.debatable
                , world.debatable == world.gossiping
                , world.gossiping == world.organised ->
                    Just world.honeymoon
                where
                  world = (setup s.game).scenario
              _ -> Nothing
        sparing opened @?= Just True
        case filing Conclude opened of
          Just Filing{key, summary, details = Just details} -> do
            let conditions = summary.conditions{Choice.honeymoon = False, Choice.debatable = False, Choice.gossiping = False, Choice.organised = False}
                entry = Entry{key, updated = "", summary = summary{conditions}}
                reviewed = after [Opened entry details] initial{archive = [entry]}
            sparing (after [Resume] reviewed) @?= Just False
            sparing (after [Start] reviewed) @?= Just False
            sparing (after [Start, Leave, Start] reviewed) @?= Just True
          _ -> assertFailure "the game should be kept"
    , testCase "a new game does not inherit the former preset of the economics, but a choice" $ do
        let next conditions = case filing Conclude opened of
              Just Filing{key, summary, details = Just details} ->
                let entry = Entry{key, updated = "", summary = summary{conditions}}
                    resumed = after [Recalled [entry] (Just (entry, details))] initial{choice = conditions}
                 in [m.choice.doctrine | m <- [resumed, after [Leave] resumed]]
              _ -> []
              where
                opened = after [ChooseDoctrine conditions.doctrine, quiet, Start, Filed "7", Conclude] initial
        next Choice.usual{Choice.doctrine = leaning 0, Choice.mainstream = False} @?= [leaning 0, leaning 0.7]
        next Choice.usual{Choice.doctrine = leaning 0} @?= [leaning 0, leaning 0]
        next Choice.usual{Choice.doctrine = leaning 0.3, Choice.mainstream = False} @?= [leaning 0.3, leaning 0.3]
    , testCase "events escalate only if the player wants them to" $ do
        let escalates choices = case (after (choices <> [Start]) initial).screen of
              Playing s -> Just ((setup s.game).scenario.volatility.escalation > 0)
              _ -> Nothing
        escalates [] @?= Just True
        escalates [ChooseEventful False] @?= Just False
        escalates [ChooseFluctuating False] @?= Just False
    , testCase "the player chooses the economics of the sandbox, but not of a scenario" $ do
        let doctrineOf choices = case (after (choices <> [Start]) initial).screen of
              Playing s -> Just (setup s.game).scenario.params.doctrine
              _ -> Nothing
        doctrineOf [] @?= Just (leaning 0.7)
        doctrineOf [ChooseDoctrine (leaning 0.6)] @?= Just (leaning 0.6)
        assertBool
          "hidden"
          (doctrineOf [ChooseVenture Assigned, ChooseDoctrine (leaning 0.6)] == doctrineOf [ChooseVenture Assigned])
    , testCase "dials are locked while time runs" $ do
        let running = after [Start, Conclude] initial
        assertBool "locked" (after [Turn PolicyRate 5] running == running)
    , testCase "regular meetings can be passed without changes" $ do
        let running = after [quiet, Start, SetCadence OnlyAlarms, Turn PolicyRate 4, Conclude] initial
        withSession (iterate tick running !! 96) \s -> do
          assertBool "still running" (phase s.game == Underway)
          reading PolicyRate (inForce s.game) @?= 4
          (latestReport s.game).time @?= 2
    , testCase "the player attends as many regular meetings as wanted" $ do
        let stops cadence =
              [ (latestReport s.game).time
              | Playing s <-
                  map (.screen) . take 4 . drop 1 $
                    iterate (untilStopped . after [Conclude]) (after [quiet, Start, SetCadence cadence] initial)
              ]
        stops EveryMeeting @?= [1 / 8, 2 / 8, 3 / 8, 4 / 8]
        stops HalfYearly @?= [1 / 2, 1, 3 / 2, 2]
        stops Yearly @?= [1, 2, 3, 4]
    , testCase "incidents stop the game only for those who care" $ do
        let opened = after [ChooseSeed 3, Start, SetCadence OnlyAlarms] initial
            stopped = untilStopped (after [Conclude] opened)
        withSession stopped \s -> case phase s.game of
          InMeeting (Prompted _) -> pure ()
          other -> assertFailure (show other)
        withSession (iterate tick (after [HeedIncidents False, Conclude] opened) !! 96) \s ->
          phase s.game @?= Underway
    , testCase "every kind of interruption is announced as what it is" $ do
        let opened = after [ChooseSeed 3, Start, SetCadence OnlyAlarms] initial
            running = after [Conclude] opened
        withSession opened \s -> moment s @?= Meeting
        withSession running \s -> moment s @?= Passing
        withSession (untilStopped running) \s -> moment s @?= Shaken
        withSession (after [CallMeeting] running) \s -> moment s @?= Summoned
    , testCase "changes are measured from the last decision, at first from a year ago" $ do
        let opened = after [quiet, Start] initial
        withSession opened \s -> (reference s).time @?= -1
        let later = untilStopped (after [Conclude] (untilStopped (after [Conclude] opened)))
        withSession later \s ->
          ((reference s).time, (latestReport s.game).time) @?= (1 / 2, 1)
    , testCase "at the end of a term, the player stays or retires" $ do
        let offered = untilStopped (after [quiet, Start, SetCadence OnlyAlarms, Conclude] initial)
        withSession offered \s -> do
          (moment s, (latestReport s.game).time) @?= (Asked, 5)
        assertBool "the clock goes on" (isJust (nextBeat (after [Answer True] offered)))
        withSession (untilStopped (after [Answer True] offered)) \s ->
          (moment s, currentTerm s.game) @?= (Asked, Just 2)
        withSession (after [Answer False] offered) \s -> moment s @?= Honoured
        assertBool "the clock stops" (isNothing (nextBeat (after [Answer False] offered)))
    , testCase "those who do not care about incidents are stopped only by alarms" $
        for_ [1 .. 20] \seed -> do
          let running =
                after [ChooseMandate CentralBankOnly, ChooseSeed seed, ChooseTenure Endless, Start, SetCadence OnlyAlarms, HeedIncidents False, Conclude] initial
          withSession (iterate tick running !! 960) \s -> case phase s.game of
            Underway -> pure ()
            InMeeting (Alarmed _) -> pure ()
            Over (Defeated _) -> pure ()
            other -> assertFailure (show other)
    , testCase "time stands still while the guide is open" $ do
        let running = after [Start, Conclude] initial
            reading' = after [ReadGuide True] running
        assertBool "stopped" (isNothing (nextBeat reading'))
        assertBool "runs again" (isJust (nextBeat (after [ReadGuide False] reading')))
        case nextBeat running of
          Just (_, stale) -> assertBool "stale beats are void" (after [stale] reading' == reading')
          Nothing -> assertFailure "the clock should run"
    , testCase "an austere government cannot be combined with full powers" $
        (after [ChooseCountry Austere, ChooseMandate WholeGovernment] initial).choice.country @?= Ordinary
    , testCase "scenarios hide the country and fix the conditions" $ do
        let started = after [ChooseSeed 5, ChooseVenture Assigned, ChooseFluctuating False, ChooseTenure Endless, Start] initial
        withSession started \s -> do
          let chosen = setup s.game
          (chosen.tenure, chosen.precision) @?= (Terms, Surveyed)
          chosen.scenario @?= organising (gossipy (debating (welcoming (learning (bargaining (assign IndebtedState CentralBankWithInfluence (Seed 5)))))))
        (after [ChooseVenture Assigned, ChooseAssignment ThriftyState, ChooseMandate WholeGovernment] initial).choice.assignment
          @?= IndebtedState
    , testCase "a country of the sandbox trades only if the player wants it" $ do
        let openness choices =
              case (after (choices <> [Start]) initial).screen of
                Playing s -> Just (setup s.game).scenario.params.openness
                _ -> Nothing
        fmap (> 0) (openness []) @?= Just True
        openness [ChooseTrading False] @?= Just 0
    , testCase "a request stands until it is withdrawn" $ do
        let opened = after [quiet, ChooseMandate CentralBankWithInfluence, Start, SetCadence EveryMeeting] initial
            meeting = untilStopped (after [Ask Tax (Just 25), Conclude] opened)
        withSession opened \s -> asked Tax s.draft @?= Nothing
        withSession meeting \s -> do
          asked Tax s.draft @?= Just 25
          let report = latestReport s.game
              usual = reading Tax (customary s.game) / 100
          assertBool "on the way" (report.taxRate > usual && report.taxRate < 0.25)
        withSession (after [Ask Tax Nothing, Conclude] meeting) \s -> asked Tax (inForce s.game) @?= Nothing
    , testCase "every demand of the government stops the time, and is answered at once" $ do
        let opened = after [ChooseMandate CentralBankWithInfluence, ChooseSeed 3, Start, SetCadence OnlyAlarms, HeedIncidents False] initial
            -- Every government wants less than this before an election.
            strict = after [Turn PolicyRate 7] opened
            demanded = case filter (withModel (isJust . freshDemand . (.game))) (take 12 (iterate (untilStopped . after [Conclude]) strict)) of
              model : _ -> model
              [] -> initial
            answer = after [Ask Tax (Just 25)] demanded
        assertBool "stopped" (isNothing (nextBeat demanded))
        withSession demanded \s -> assertBool "nothing to bargain for" (not (bargainOffered s))
        withSession answer \s -> assertBool "bargain" (bargainOffered s)
        withSession (after [Pledge True, Conclude] answer) \s ->
          fmap (.promised) (relations s.game >>= (.demand)) @?= Just True
        withSession (after [Pledge True, Ask Tax Nothing, Conclude] answer) \s ->
          fmap (.promised) (relations s.game >>= (.demand)) @?= Just False
    , testCase "the sandbox can keep the nature of a country fixed" $ do
        let learns s = (setup s.game).scenario.learning
        withSession (after [Start] initial) (\s -> learns s @?= True)
        withSession (after [ChooseLearning False, Start] initial) (\s -> learns s @?= False)
    , testCase "the sandbox can do without demands" $
        withSession (after [ChooseMandate CentralBankWithInfluence, ChoosePressing False, Start] initial) \s ->
          isNothing (relations s.game) @?= True
    , testCase "time stands still while the player thinks about resigning" $ do
        let running = after [Start, Conclude] initial
            doubting = after [Doubt True] running
        assertBool "stopped" (isNothing (nextBeat doubting))
        assertBool "runs again" (isJust (nextBeat (after [Doubt False] doubting)))
        withSession (after [Resign] doubting) \s -> do
          phase s.game @?= Over Resigned
          moment s @?= Honoured
        withSession (after [Resign] (after [Start] initial)) \s -> phase s.game @?= Over Resigned
    , testCase "time stands still behind the scenes" $ do
        let running = after [Start, Conclude] initial
            peeking = after [Peek True] running
        assertBool "ran before" (isJust (nextBeat running))
        withSession peeking \s -> assertBool "shown" (isJust s.backstage)
        assertBool "stopped" (isNothing (nextBeat peeking))
        assertBool "runs again" (isJust (nextBeat (after [Peek False] peeking)))
    , testCase "a scenario keeps its secrets until the end" $ do
        let started = after [ChooseVenture Assigned, ChooseAssignment BoomingFirms, Start, Peek True] initial
        withSession started \s -> assertBool "hidden" (isNothing s.backstage)
    , testCase "after a defeat, the player can return to the warning" $ do
        let reckless = [quiet, ChooseCountry Overborrowed, ChooseRegime Overthrowable, Start, SetCadence OnlyAlarms, Turn PolicyRate 15]
            lost = case dropWhile (not . finished) (take 40 (iterate (untilStopped . after [Conclude]) (after reckless initial))) of
              model : _ -> model
              [] -> initial
            finished model = case model.screen of
              Playing s | Over _ <- phase s.game -> True
              _ -> False
        assertBool "lost" (finished lost)
        withSession (after [Rewind] lost) \s -> case phase s.game of
          InMeeting (Alarmed _) -> pure ()
          other -> assertFailure (show other)
    , testCase "starting again repeats the same history" $ do
        let seeded = after [ChooseSeed 7, ChooseRegime Overthrowable, Start] initial
            passing = after [SetCadence OnlyAlarms, HeedIncidents False, Conclude]
            first = iterate tick (passing seeded) !! 60
            again = iterate tick (passing (after [Start] first)) !! 60
        withSession first \a ->
          withSession again \b -> history a.game @?= history b.game
    ]

-- | Neither fluctuations nor incidents.
quiet :: Message
quiet = ChooseFluctuating False

after :: [Message] -> Model -> Model
after messages model = foldl' (flip respond) model messages

tick :: Model -> Model
tick model = maybe model (\(_, beat) -> respond beat model) (nextBeat model)

untilStopped :: Model -> Model
untilStopped = until (isNothing . nextBeat) tick

withModel :: (Session -> Bool) -> Model -> Bool
withModel f model = case model.screen of
  Playing s -> f s
  _ -> False

withSession :: Model -> (Session -> Assertion) -> Assertion
withSession model f = case model.screen of
  Playing s -> f s
  _ -> assertFailure "no game has been started"
