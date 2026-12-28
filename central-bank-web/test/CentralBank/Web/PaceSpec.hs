module CentralBank.Web.PaceSpec (test_pace) where

import Data.Foldable (for_)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import CentralBank.Web.Archive (Entry (..))
import CentralBank.Web.Model

test_pace :: TestTree
test_pace =
  testGroup
    "CentralBank.Web.Pace"
    [ testCase "every pace comes back from its JSON" $
        for_
          [ Pace{speed, cadence, heedsIncidents}
          | speed <- [minBound .. maxBound]
          , cadence <- [minBound .. maxBound]
          , heedsIncidents <- [False, True]
          ]
          \p -> decodePace (encodePace p) @?= p
    , testCase "whatever is missing or unknown is as usual" $ do
        map decodePace ["", "{}", "[]", "not JSON", "{\"speed\":3}"]
          @?= replicate 5 usualPace
        decodePace "{\"speed\":\"Fast\",\"cadence\":\"Hourly\"}"
          @?= usualPace{speed = Fast}
    , testCase "the pace stays when a game is left, resumed or begun" $ do
        let remembered = Pace{speed = Fast, cadence = Yearly, heedsIncidents = False}
            begun = after [Paced remembered, Start, Filed "7", Conclude] initial
        begun.pace @?= remembered
        (after [Leave, Start] begun).pace @?= remembered
        case filing Conclude begun of
          Just Filing{key, summary, details = Just details} -> do
            let entry = Entry{key, updated = "", summary}
                back = Recalled [entry] (Just (entry, details))
            -- The browser may answer in any order.
            assertBool "same" (after [Paced remembered, back] initial == after [back, Paced remembered] initial)
          _ -> assertFailure "the game should be kept"
    , testCase "changing the pace does not change the game" $ do
        let running = after [Start, Conclude] initial
            changed = after [SetCadence OnlyAlarms, HeedIncidents False] running
        assertBool "same" (changed{pace = running.pace} == running)
    ]
  where
    after messages model = foldl' (flip respond) model messages
