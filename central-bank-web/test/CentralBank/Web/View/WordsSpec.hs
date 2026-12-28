module CentralBank.Web.View.WordsSpec (test_words) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import CentralBank.Economy (stepsPerYear)
import CentralBank.Web.View.Words

test_words :: TestTree
test_words =
  testGroup
    "CentralBank.Web.View.Words"
    [ testCase "the time left counts the months of the dates on the screen" $ do
        let deadline = stepsPerYear - stepsPerYear `div` 8 -- In the middle of November.
            november = 10 * stepsPerYear `div` 12
        map (`timeLeft` deadline) [0, november - 1, november, deadline, deadline + 1]
          @?= [ "期限まであと10か月"
              , "期限まであと1か月"
              , "今月が期限"
              , "今月が期限"
              , "今月が期限"
              ]
    ]
