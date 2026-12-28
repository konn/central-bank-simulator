module CentralBank.GameSpec (test_game) where

import Data.Foldable (for_, toList)
import Data.Functor.Identity (runIdentity)
import Data.List (sort, unfoldr)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.MonadicStreamFunction (embed)
import Test.Falsify (Property, discard, gen)
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import CentralBank.Arbitrary
import CentralBank.Countries
import CentralBank.Disturbance
  ( Incident (..)
  , ordinary
  , still
  )
import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params (calibrate)
import CentralBank.Fiscal (Authority (..), unattached)
import CentralBank.Game
import CentralBank.Random (Seed (..))
import CentralBank.Report
import CentralBank.Simulation
import CentralBank.Survey (Precision (..))

test_game :: TestTree
test_game =
  testGroup
    "CentralBank.Game"
    [ testProperty "time stands still during a meeting, however long it takes" $ do
        g <- anyGame
        check "stopped" (isMeeting g)
        check "unchanged" (advance g == g && toList (history (advance g)) == toList (history g))
    , testCase "nobody takes office in a country that has already fallen" $
        for_ [minBound .. maxBound] $ \country ->
          -- The last two had two runs on the banks under the predecessor.
          for_ ([1 .. 20] <> [339, 373]) $ \seed -> do
            g <- start (Setup (sandbox country CentralBankOnly ordinary Overthrowable) (Seed seed) Terms Surveyed)
            phase g @?= InMeeting Inaugural
    , testProperty "outside of meetings, decisions change nothing" $ do
        g <- decide <$> anyAction <*> anyGame
        action <- anyAction
        check "unchanged" (decide action g == g)
    , testProperty "the reports are those of the simulation under the settings in force" $ do
        g <- gameMeasured Exact
        actions <- mapM (const anyAction) [1 .. 8 :: Int]
        let course = playThrough actions g
            -- The settings that applied during each step, starting with the first instant.
            applied = map inherited [-lead .. -1] <> map inForce (g : course)
            inherited n = predecessor world cal (fromIntegral n * timeStep) Nothing
            cal = either (error . show) id (calibrate world.params)
            lead = world.priorYears * stepsPerYear
            world = (setup g).scenario
            expected machine =
              [publish x | World{outcome = Running x} <- runIdentity (embed machine (zip applied relating))]
            -- The simulation does not know the polls.
            survived =
              [ x{approval = Nothing}
              | x <- reverse (toList (history (NonEmpty.last (g :| course))))
              ]
            -- Nobody bargains before the player takes office.
            relating = replicate (lead + 1) unattached <> map rapport (g : course)
        case negotiate (setup g).scenario (setup g).seed of
          Left _ -> discard
          Right machine -> check "same reports" (survived == expected machine)
    , testProperty "the governor can resign at any time, and is never asked again" $ do
        g <- anyGame
        actions <- mapM (const anyAction) [1 .. 4 :: Int]
        let end = NonEmpty.last (g :| playThrough actions g)
            left = resign end
        check "over" (phase left == case phase end of Over why -> Over why; Reappointed _ -> Over Retired; _ -> Over Resigned)
        check "for good" (all ((== left) . ($ left)) [advance, callMeeting, stay, resign, decide (inForce left)])
        check "nothing else changed" (toList (history left) == toList (history end))
    , testCase "regular meetings are held eight times a year" $ do
        g <- start (Setup (sandbox Ordinary CentralBankOnly still Overthrowable) (Seed 0) Endless Exact)
        let stops = [latestReport x | x <- playThrough (replicate 16 (inForce g)) g, isMeeting x]
        map (.time) stops @?= [fromIntegral n / 8 | n <- [1 .. 16 :: Int]]
    , testCase "the player inherits the years of a predecessor" $ do
        g <- start (Setup (sandbox Ordinary CentralBankOnly ordinary Overthrowable) (Seed 3) Endless Exact)
        let times = map (.time) (toList (history g))
        (take 1 times, minimum times) @?= ([0], fromIntegral (-predecessorYears))
        phase g @?= InMeeting Inaugural
        assertBool "something has happened already" (not (null (news g)))
    , testProperty "the points in each field add up to the overall trust" $ do
        g <- anyGame
        actions <- mapM (const anyAction) [1 .. 16 :: Int]
        let sums x = x.trustInPrices + x.trustInJobs + x.trustInFinance
        check "equal" (and [near 1e-9 x.trust (sums x) | x <- map latestReport (playThrough actions g)])
    , testProperty "every incident is reported once, and prompts a meeting" $ do
        g <- anyGame
        actions <- mapM (const anyAction) [1 .. 40 :: Int]
        let course = playThrough actions g
            final = NonEmpty.last (g :| course)
            now = (latestReport final).time
            opening = fromIntegral (-(setup g).scenario.priorYears)
            due =
              [ x.kind
              | x <- takeWhile ((<= now) . (.begins)) (incidentsOf (setup g).scenario (setup g).seed)
              , x.begins > opening
              ]
            told =
              [ kind
              | News{event = Happened kind} <- news final
              ]
        check (show (due, reverse told)) (sameKinds due told)
        check "met" (and [phase x /= Underway | x <- course, justHappened x])
    , testProperty "more support for the banks takes two meetings, less takes none" $ do
        g <- anyGame
        level <- gen (between 0 4)
        let before = support (inForce g)
            steps = take approvalTicks (iterate forward (decide (asking level g) g))
            forward x = advance (if isMeeting x then decide (asking level x) x else x)
            levels = map (support . inForce) steps
        check (show levels) (all (== min before level) levels)
        case reverse steps of
          lastBefore : _
            | not (isOver (forward lastBefore)) ->
                check "approved" (support (inForce (forward lastBefore)) == level)
          _ -> discard
    , testCase "rising unrest interrupts the game before it is lost" $ do
        let reckless regime = do
              g <- start (Setup (sandbox Overborrowed WholeGovernment still regime) (Seed 0) Endless Exact)
              let calmly = inForce g
                  harsh =
                    Action
                      { policy = neutralPolicy{policyRate = 0.07, bondShareTarget = 0.25}
                      , wishes = calmly.wishes
                      , appeal = silent
                      }
              pure (playThrough (replicate 160 harsh) g)
        doomed <- reckless Overthrowable
        let alarms = [level | x <- doomed, InMeeting (Alarmed level) <- [phase x]]
        alarms @?= [Warning, Emergency]
        [why | x <- doomed, Over why <- [phase x]] @?= [Defeated (Overthrown Coup)]
        patient <- reckless Unshakeable
        assertBool "goes on" (null [() | x <- patient, Over (Defeated _) <- [phase x]])
        assertBool "for longer" (length patient > length doomed)
    , testCase "after every term, a trusted governor may stay or go" $ do
        g <- start (Setup (sandbox Ordinary CentralBankOnly still Overthrowable) (Seed 0) Terms Exact)
        let course = playThrough (replicate 120 (inForce g)) g
            offers = [x | x <- course, Reappointed _ <- [phase x]]
        map (\x -> ((latestReport x).time, currentTerm x)) offers @?= [(5, Just 1), (10, Just 2), (15, Just 3)]
        for_ offers $ \x -> do
          assertBool "waits" (advance x == x)
          assertBool "answers first" (decide (inForce x) x == x)
          (phase (stay x), currentTerm (stay x)) @?= (InMeeting Regular, (+ 1) <$> currentTerm x)
          phase (retire x) @?= Over Retired
    , testCase "without terms, nobody asks" $ do
        g <- start (Setup (sandbox Ordinary CentralBankOnly still Overthrowable) (Seed 0) Endless Exact)
        [() | x <- playThrough (replicate 60 (inForce g)) g, Reappointed _ <- [phase x]] @?= []
    , testCase "the less the governor is trusted, the more often the term is the last" $ do
        let harsh g = Action{policy = neutralPolicy{policyRate = 0.08, bondShareTarget = 0.25}, wishes = (inForce g).wishes, appeal = silent}
            result action seed = do
              g <- start (Setup (sandbox Ordinary CentralBankOnly ordinary Unshakeable) (Seed seed) Terms Exact)
              pure (last (takeUntil termIsOver (playThrough (repeat (action g)) g)))
            termIsOver x = phase x == Over Dismissed || (latestReport x).time >= 5
        gentle <- traverse (result inForce) [1 .. 40]
        strict <- traverse (result harsh) [1 .. 40]
        let share xs = fromIntegral (length [() | x <- xs, phase x /= Over Dismissed]) / 40 :: Double
            expected xs = sum (map (renewalChance unattached . latestReport) xs) / 40
        assertBool (show (share gentle, share strict)) (share gentle > share strict)
        for_ [gentle, strict] $ \xs ->
          assertBool (show (share xs, expected xs)) (abs (share xs - expected xs) < 0.2)
    , testProperty "a change of government is reported and prompts a meeting; the player's own never changes" $ do
        g <- anyGame
        actions <- mapM (const anyAction) [1 .. 40 :: Int]
        let course = playThrough actions g
            changes = [new | (old, new) <- zip (g : course) course, rulers old /= rulers new]
            told = [party | x <- take 1 (reverse course), News{event = GovernmentFormed party} <- news x]
        check "told" (map Just (reverse told) == map rulers changes)
        check "met" (all ((/= Underway) . phase) changes)
        check "own" (not ((setup g).scenario.authority == ConsolidatedGovernment) || null changes)
    , testCase "every country on offer survives a year of doing nothing" $
        for_ [minBound .. maxBound] $ \mandate ->
          for_ (countriesFor mandate) $ \country -> do
            g <- start (Setup (sandbox country mandate ordinary Overthrowable) (Seed 1) Endless Exact)
            assertBool (show (mandate, country)) $
              not (any isOver (playThrough (replicate 8 (inForce g)) g))
    ]
  where
    support x = x.wishes.bankSupport
    sameKinds xs ys = sort xs == sort ys
    justHappened x =
      not
        ( null
            [ ()
            | News{time, event = Happened _} <- news x
            , time == (latestReport x).time
            ]
        )
    asking level x =
      let current = inForce x
          wishes = current.wishes :: FiscalInput
       in Action
            { policy = current.policy
            , wishes = wishes{bankSupport = level}
            , appeal = silent
            }

start :: Setup -> IO Game
start = either (assertFailure . show) pure . begin

{- | A new game under arbitrary circumstances, in its first meeting. Without the countries
that the predecessor has lost already, which the game never offers.
-}
anyGame :: Property Game
anyGame = gen (Gen.elem (Exact :| [Surveyed])) >>= gameMeasured

gameMeasured :: Precision -> Property Game
gameMeasured precision = do
  scenario <- gen genScenario
  seed <- gen (Gen.inRange (Range.inclusive (0, 1000000)))
  tenure <- gen (Gen.elem (Endless :| [Terms]))
  case begin (Setup scenario (Seed seed) tenure precision) of
    Right g | not (isOver g) -> pure g
    _ -> discard

anyAction :: Property Action
anyAction = do
  x <- gen genInputs
  pure Action{policy = x.policy, wishes = x.fiscal, appeal = appealing x.fiscal}

{- | Every state after the given one, with one decision for each meeting. Stops
when the decisions run out or the game is over.
-}
playThrough :: [Action] -> Game -> [Game]
playThrough = curry (unfoldr next)
  where
    next (actions, g) = case (phase g, actions) of
      (Over _, _) -> Nothing
      (InMeeting _, []) -> Nothing
      (Reappointed _, _) -> next (actions, stay g)
      (InMeeting _, action : rest) -> emit rest (advance (decide action g))
      (Underway, _) -> emit actions (advance g)
    emit rest g = Just (g, (rest, g))

-- | Up to and including the first match.
takeUntil :: (a -> Bool) -> [a] -> [a]
takeUntil p = foldr (\x rest -> if p x then [x] else x : rest) []

isMeeting, isOver :: Game -> Bool
isMeeting g = case phase g of InMeeting _ -> True; _ -> False
isOver g = case phase g of Over _ -> True; _ -> False
