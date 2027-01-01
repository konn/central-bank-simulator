module CentralBank.ReplaySpec (test_replay) where

import Test.Falsify (discard)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)

import CentralBank.Arbitrary
import CentralBank.Courses
import CentralBank.Game
import CentralBank.Replay

test_replay :: TestTree
test_replay =
  testGroup
    "CentralBank.Replay"
    [ testProperty "retrace (setup g) (courseOf g) == Just g" $ do
        g <- anyCourse
        check "same game" (retrace (setup g) (courseOf g) == Just g)
        check
          "same statistics"
          (fmap history (retrace (setup g) (courseOf g)) == Just (history g))
    , testProperty "amend (changes a b) a == b" $ do
        a <- anyAction
        b <- anyAction
        check "same settings" (amend (changes a b) a == b)
        check "no change" (null (changes a a))
    , testProperty "a course that skips a meeting is refused" $ do
        g <- anyCourse
        let course = courseOf g
        case course.decisions of
          first : _ : later ->
            check
              "refused"
              (retrace (setup g) course{decisions = first : later} /= Just g)
          _ -> discard
    ]
