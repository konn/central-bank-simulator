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
import CentralBank.Disturbance (Incident (..), ordinary, still)
import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Game
import CentralBank.Random (Seed (..))
import CentralBank.Report
import CentralBank.Simulation

test_game :: TestTree
test_game =
  testGroup
    "CentralBank.Game"
    [ testProperty "time stands still during a meeting, however long it takes" $ do
        g <- anyGame
        check "stopped" (isMeeting g)
        check "unchanged" (advance g == g && toList (history (advance g)) == toList (history g))
    , testProperty "outside of meetings, decisions change nothing" $ do
        g <- decide <$> anyAction <*> anyGame
        action <- anyAction
        check "unchanged" (decide action g == g)
    , testProperty "the reports are those of the simulation under the settings in force" $ do
        g <- anyGame
        actions <- mapM (const anyAction) [1 .. 8 :: Int]
        let course = playThrough actions g
            -- The settings that applied during each step, starting with the first instant.
            applied = replicate inherited (inForce g) <> map inForce (g : course)
            inherited = (setup g).scenario.priorYears * stepsPerYear
            expected machine =
              [publish x | Running x <- runIdentity (embed machine applied)]
            survived = reverse (toList (history (NonEmpty.last (g :| course))))
        case simulate (setup g).scenario (setup g).seed of
          Left _ -> discard
          Right machine -> check "same reports" (survived == expected machine)
    , testCase "regular meetings are held eight times a year" $ do
        g <- start (Setup (sandbox Ordinary CentralBankOnly still Overthrowable) (Seed 0))
        let stops = [latestReport x | x <- playThrough (replicate 16 (inForce g)) g, isMeeting x]
        map (.time) stops @?= [fromIntegral n / 8 | n <- [1 .. 16 :: Int]]
    , testCase "the player inherits the years of a predecessor" $ do
        g <- start (Setup (sandbox Ordinary CentralBankOnly ordinary Overthrowable) (Seed 3))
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
            told = [kind | News{event = Happened kind} <- news final]
        check (show (due, reverse told)) (sameKinds due told)
        check "met" (and [isMeeting x | x <- course, not (isOver x), justHappened x])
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
              g <- start (Setup (sandbox Overborrowed WholeGovernment still regime) (Seed 0))
              let calmly = inForce g
                  harsh =
                    Action
                      { policy = PolicyInput{policyRate = 0.07, bondShareTarget = 0.25}
                      , wishes = calmly.wishes
                      }
              pure (playThrough (replicate 160 harsh) g)
        doomed <- reckless Overthrowable
        let alarms = [level | x <- doomed, InMeeting (Alarmed level) <- [phase x]]
        alarms @?= [Warning, Emergency]
        [why | x <- doomed, Over why <- [phase x]] @?= [Overthrown Coup]
        patient <- reckless Unshakeable
        assertBool "goes on" (null [() | x <- patient, Over (Overthrown _) <- [phase x]])
        assertBool "for longer" (length patient > length doomed)
    , testCase "every country on offer survives a year of doing nothing" $
        for_ [minBound .. maxBound] $ \mandate ->
          for_ (countriesFor mandate) $ \country -> do
            g <- start (Setup (sandbox country mandate ordinary Overthrowable) (Seed 1))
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
       in Action{policy = current.policy, wishes = wishes{bankSupport = level}}

start :: Setup -> IO Game
start = either (assertFailure . show) pure . begin

-- | A new game under arbitrary circumstances, in its first meeting.
anyGame :: Property Game
anyGame = do
  scenario <- gen genScenario
  seed <- gen (Gen.inRange (Range.inclusive (0, 1000000)))
  either (const discard) pure (begin (Setup scenario (Seed seed)))

anyAction :: Property Action
anyAction = do
  x <- gen genInputs
  pure Action{policy = x.policy, wishes = x.fiscal}

{- | Every state after the given one, with one decision for each meeting. Stops
when the decisions run out or the game is over.
-}
playThrough :: [Action] -> Game -> [Game]
playThrough = curry (unfoldr next)
  where
    next (actions, g) = case (phase g, actions) of
      (Over _, _) -> Nothing
      (InMeeting _, []) -> Nothing
      (InMeeting _, action : rest) -> emit rest (advance (decide action g))
      (Underway, _) -> emit actions (advance g)
    emit rest g = Just (g, (rest, g))

isMeeting, isOver :: Game -> Bool
isMeeting g = case phase g of InMeeting _ -> True; _ -> False
isOver g = case phase g of Over _ -> True; _ -> False
