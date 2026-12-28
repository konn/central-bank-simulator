module CentralBank.Web.ThemeSpec (test_theme) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import CentralBank.Web.Model
import CentralBank.Web.Theme

test_theme :: TestTree
test_theme =
  testGroup
    "CentralBank.Web.Theme"
    [ testCase "every theme is found again by its key" $
        [themeFrom (themeKey t) | t <- [minBound .. maxBound]]
          @?= [minBound .. maxBound]
    , testCase "an unknown key follows the device" $
        themeFrom "sepia" @?= Automatic
    , testCase "changing the theme changes nothing else in a running game" $ do
        let running = foldl' (flip respond) initial [Start, Conclude]
        assertBool "same game, other colours" $
          respond (SetTheme Dark) running == running{theme = Dark}
    ]
