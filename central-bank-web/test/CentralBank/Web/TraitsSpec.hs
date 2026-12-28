module CentralBank.Web.TraitsSpec (test_traits) where

import Data.Foldable (for_)
import Data.List (isInfixOf)
import Data.Maybe (isJust, isNothing)
import Miso.String (fromMisoString)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import CentralBank.Assignments
import CentralBank.Countries
import CentralBank.Economy.Dynamics (unshaped)
import CentralBank.Economy.Params
import CentralBank.Random (Seed (..))
import CentralBank.Scenarios (conventional)
import CentralBank.Simulation (Scenario (..))
import CentralBank.Web.Traits

test_traits :: TestTree
test_traits =
  testGroup
    "CentralBank.Web.Traits"
    [ testCase "the ordinary country does not differ from itself" $
        for_ [conventional, trading conventional] \world ->
          assertBool "no contrast" (all (isNothing . (.contrast)) (traitsOf unshaped world))
    , testCase "every difference is told by comparison with the ordinary country" $
        for_ [assign a CentralBankOnly (Seed n) | a <- assignmentsFor CentralBankOnly, n <- [0 .. 4]] \world -> do
          let stories = [fromMisoString s | Just s <- map (.contrast) (traitsOf unshaped world)] :: [String]
          assertBool "some difference" (not (null stories))
          for_ stories \story ->
            assertBool story ("基準の国" `isInfixOf` story || "MMTの考え" `isInfixOf` story || "ほとんどゼロ" `isInfixOf` story)
    , testCase "more and less of a trait are told differently" $ do
        let world factor =
              conventional
                { params =
                    (opened baseline)
                      { investmentRateSensitivity = factor * 0.2
                      , defaultSensitivity = factor * 15
                      , socialFragility = factor * 0.8
                      , openness = factor * 0.15
                      }
                }
            told factor = [(t.name, t.contrast) | t <- traitsOf unshaped (world factor), isJust t.contrast]
        map fst (told 0.5) @?= map fst (told 2)
        length (told 2) @?= 4
        for_ (zip (told 0.5) (told 2)) \((name, less), (_, more)) ->
          assertBool (fromMisoString name) (less /= more)
    ]
