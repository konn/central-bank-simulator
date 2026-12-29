module CentralBank.Web.TextsSpec (test_texts) where

import Data.Aeson (Value (..), encode, object, (.=))
import Data.Aeson.Key (Key)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Foldable (for_)
import Data.List (isInfixOf, nub)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Yaml (decodeFileThrow)
import Miso.String (fromMisoString, ms)
import System.Directory (doesFileExist)
import Test.Falsify (Property, assert, gen)
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Predicate qualified as P
import Test.Falsify.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import CentralBank.Assignments (assign)
import CentralBank.Bubble (Craze (..), Fad (..))
import CentralBank.Council (Turn (..))
import CentralBank.Countries
import CentralBank.Disturbance (IncidentKind (..))
import CentralBank.Economy
import CentralBank.Fiscal (Party (..), ReliefKind (..))
import CentralBank.Game
import CentralBank.Random (Seed (..))
import CentralBank.Report
import CentralBank.Wages (Stage (..))
import CentralBank.Web.Texts (Texts (..), readTexts)
import CentralBank.Web.View.Words

test_texts :: TestTree
test_texts =
  testGroup
    "CentralBank.Web.Texts"
    [ testCase "every blank of the shipped texts gets a value" $ do
        texts <- shipped >>= accepted
        let events =
              [ReliefEnacted kind 0.012 | kind <- reliefs]
                <> map ReliefExpired reliefs
                <> [ShortageBegan, ShortageEnded, BailoutBegan, BailoutRepaid]
                <> [BanksFailed, ReservesRanShort, ReservesRestored]
                <> [ForeignReservesRanLow]
                <> map AlarmRaised [minBound ..]
                <> map DebtDoubted [minBound ..]
                <> map Happened (filter (`notElem` [Mania, BubbleBurst]) [minBound ..])
                <> [Raving (Fad n) craze | n <- [0 .. 40], craze <- crazes]
                <> map GovernmentFormed [minBound ..]
                <> [Negotiated (turn claim) | turn <- [Demanded, Complied, Defied], claim <- [minBound ..]]
                <> map Negotiated [PromiseBroken, Obeyed]
                <> map Rallied [minBound ..]
                <> [Changed habit stronger | habit <- [minBound ..], stronger <- [True, False]]
            occasions =
              [Inaugural, Regular, Extraordinary]
                <> map Alarmed [minBound ..]
                <> map Mistrusted [minBound ..]
                <> map Prompted (filter (`notElem` [Mania, BubbleBurst]) [minBound ..])
                <> [Gripped (Fad n) craze | n <- [0 .. 9], craze <- [Began, Burst, Settled]]
                <> map Pressed [Spreading, Raging]
                <> map Reformed [minBound ..]
                <> map Consulted [minBound ..]
            reliefs = [CashPayment, TaxCut]
            crazes = [Trending, Began, Burst, Settled] <> map Overheated [1 .. 9]
            scenarios =
              [assign what CentralBankOnly (Seed 1) | what <- [minBound ..]]
        for_ events (complete . headline texts (Seed 5))
        for_ occasions $ \x -> for_ scenarios $ \y -> do
          let (title, story) = occasionWords texts y (Seed 5) 0.25 (Just Builders) x
          complete title
          complete story
        for_ [minBound ..] $ \mandate ->
          for_ endings' $ \why -> do
            complete (endingStory texts mandate why)
            complete (finalHeadline texts mandate why)
    , testCase "every fad has its time before any returns, and headlines vary" $ do
        texts <- shipped >>= accepted
        let names seed = [fadName texts (Seed seed) (Fad n) | n <- [0 .. length texts.fads - 1]]
            written craze = nub [headline texts (Seed n) (Raving (Fad 0) craze) | n <- [0 .. 199]]
        for_ [0 .. 20] $ \seed -> length (nub (names seed)) @?= length texts.fads
        for_ [Trending, Began, Overheated 1, Overheated 5, Burst, Settled] $ \craze ->
          assertBool (show craze) (length (written craze) > length texts.fads)
    , testCase "the headlines about one growing bubble all differ" $ do
        texts <- shipped >>= accepted
        for_ [0 .. 60] $ \seed -> for_ [0 .. 7] $ \fad -> do
          let course = [headline texts (Seed seed) (Raving (Fad fad) (Overheated n)) | n <- [1 .. 9]]
          length (nub course) @?= length course
    , testCase "the meetings about bubbles are told in several ways" $ do
        texts <- shipped >>= accepted
        let calm = assign minBound CentralBankOnly (Seed 1)
            told craze =
              [occasionWords texts calm (Seed n) 1 Nothing (Gripped (Fad 0) craze) | n <- [0 .. 199]]
        for_ [Began, Burst, Settled] $ \craze -> do
          assertBool (show craze) (length (nub (map fst (told craze))) > length texts.fads)
          assertBool (show craze) (length (nub (map snd (told craze))) > 2)
    , testCase "several wordings where only one can be used are reported"
        $ rejected "parties.Builders.name can have only one wording"
        $ within "parties"
        $ KeyMap.insert "Builders"
        $ object ["name" .= ["a", "b" :: String], "story" .= ("c" :: String)]
    , testCase "an entry that is missing is reported"
        $ rejected "parties lacks an entry: Builders"
        $ within "parties" (KeyMap.delete "Builders")
    , testCase "an entry that the game does not know is reported"
        $ rejected "parties has an unknown entry: Bulders"
        $ within "parties" (KeyMap.insert "Bulders" (String ""))
    , testCase "a blank that the game does not fill is reported"
        $ rejected "headlines.GovernmentFormed cannot use {name}"
        $ within "headlines" (KeyMap.insert "GovernmentFormed" (String "{name}"))
    , testCase "a blank that is not closed is reported"
        $ rejected "headlines.BanksFailed has a { without a }"
        $ within "headlines" (KeyMap.insert "BanksFailed" (String "a {b"))
    , testProperty "no light story returns before all others have been told" lightNews
    ]
  where
    endings' =
      [Dismissed, Retired, Resigned]
        <> map (Defeated . Overthrown) [minBound ..]
        <> map (Defeated . BrokenDown) [minBound ..]
    complete text =
      assertBool (show text) ('{' `notElem` (fromMisoString text :: String))
    rejected problem change = do
      file <- shipped
      case readTexts (ms (encode (change file))) of
        Left found ->
          assertBool (show found) (problem `isInfixOf` fromMisoString found)
        Right _ -> assertFailure "accepted"

-- | However many stories the file has.
lightNews :: Property ()
lightNews = do
  count <- gen (Gen.inRange (Range.inclusive (1, 60)))
  seed <- gen (Gen.inRange (Range.inclusive (0, 999999999)))
  start <- gen (Gen.inRange (Range.inclusive (0, 100)))
  let stories = 1 :| [2 .. count] :: NonEmpty Int
      told =
        map
          (pastime (NonEmpty.map ms stories) seed)
          [start - 18 .. start - 19 + count]
  assert (P.eq P..$ ("different", length (nub told)) P..$ ("told", count))

within :: Key -> (KeyMap.KeyMap Value -> KeyMap.KeyMap Value) -> Value -> Value
within title change = \case
  Object file ->
    Object (KeyMap.mapWithKey (\k -> if k == title then inside else id) file)
  other -> other
  where
    inside = \case
      Object entries -> Object (change entries)
      other -> other

accepted :: Value -> IO Texts
accepted file =
  either (assertFailure . fromMisoString) pure (readTexts (ms (encode file)))

-- | The tests run in the folder of the package, or by hand in that of the project.
shipped :: IO Value
shipped = do
  here <- doesFileExist "texts/ja.yaml"
  decodeFileThrow
    (if here then "texts/ja.yaml" else "central-bank-web/texts/ja.yaml")
