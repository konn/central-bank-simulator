module CentralBank.Web.ArchiveSpec (test_archive) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (isJust, isNothing)
import Data.Text qualified as T
import Miso.JSON (Value, encodePure, object, (.=))
import Miso.String (MisoString, fromMisoString, ms)
import Test.Falsify (Property, assert, gen)
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Predicate qualified as P
import Test.Falsify.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import CentralBank.Assignments (assignmentsFor)
import CentralBank.Countries (countriesFor)
import CentralBank.Economy (Regime (..))
import CentralBank.Economy.Params (Doctrine (..), leaning)
import CentralBank.Fiscal (Authority (..), moderate)
import CentralBank.Game
import CentralBank.Replay (Course (..))
import CentralBank.Report (Report (..))
import CentralBank.Simulation (Scenario (..))
import CentralBank.Web.Archive
import CentralBank.Web.Choice
import CentralBank.Web.Dial

test_archive :: TestTree
test_archive =
  testGroup
    "CentralBank.Web.Archive"
    [ testProperty "a game comes back from its JSON, and is the same" $ do
        choice <- anyChoice
        g <- anyGame choice
        let kept = decodeDetails (encodeDetails (detailsOf g))
        equal "details" kept (Just (detailsOf g))
        equal "game" (kept >>= reopen choice) (Just g)
    , testProperty "decodeSummary (encodeSummary s) == Just s" $ do
        choice <- anyChoice
        g <- anyGame choice
        title <- gen (Gen.elem ("" :| ["二度目の挑戦", "\"\\ \n 😀"]))
        let s = summarise title choice g
        equal "summary" (decodeSummary (encodeSummary s)) (Just s)
    , testCase "a game from before a condition, a setting or a figure existed can be read" $ do
        let old = without "\"trading\":true," . without "\"venture\":\"FreePlay\","
        fmap (.conditions) (decodeSummary (old (encodeSummary summary))) @?= Just usual
        case decodeDetails (renamed "landPrices" "formerFigure" (encodeDetails details)) of
          Nothing -> assertFailure "the details cannot be read"
          Just d -> do
            map (.landPrices) (take 2 (NonEmpty.toList d.reports)) @?= [1, 1]
            fmap (.inflation) d.reports @?= fmap (.inflation) details.reports
            d.course @?= details.course
        case decodeDetails (renamed "policyRate" "formerSetting" (encodeDetails details)) of
          Nothing -> assertFailure "the details cannot be read"
          Just d -> assertBool "another game" (isNothing (reopen usual d))
    , testCase "a game from before the polls were kept goes on, and then has them" $ do
        case decodeDetails (renamed "approval" "formerFigure" (encodeDetails details)) of
          Nothing -> assertFailure "the details cannot be read"
          Just d -> do
            fmap (.approval) d.reports @?= (Nothing <$ d.reports)
            fmap (all (isJust . (.approval)) . history) (reopen usual d) @?= Just True
        assertBool "kept" (all (isJust . (.approval)) details.reports)
    , testCase "a game from another model can be read, but not continued" $ do
        assertBool "continued" (isJust (reopen usual details))
        let changed = details{reports = fmap warmer details.reports}
            warmer x = x{inflation = x.inflation + 0.001}
        assertBool "refused" (isNothing (reopen usual changed))
        let skipped = details{course = details.course{decisions = []}}
        assertBool "refused" (isNothing (reopen usual skipped))
    , testCase "a game from before the council goes on without demands, and with a country that never changes" $ do
        let calm = usual{pressing = False, learning = False, honeymoon = False, debatable = False, gossiping = False, organised = False}
            former = summarise "旧作" calm sample
            old = without "\"pressing\":false," . without "\"learning\":false," . without "\"honeymoon\":false," . without "\"debatable\":false," . without "\"gossiping\":false," . without "\"organised\":false,"
        fmap (.conditions) (decodeSummary (old (encodeSummary former))) @?= Just calm
        (setupOf calm).scenario.authority @?= PersuadableGovernment moderate
        (setupOf calm).scenario.learning @?= False
        (setupOf calm).scenario.honeymoon @?= False
        (setupOf usual).scenario.honeymoon @?= True
        (setupOf calm).scenario.debatable @?= False
        (setupOf usual).scenario.debatable @?= True
        (setupOf calm).scenario.gossiping @?= False
        (setupOf usual).scenario.gossiping @?= True
        (setupOf calm).scenario.organised @?= False
        (setupOf usual).scenario.organised @?= True
        (setupOf usual).scenario.learning @?= True
        (setupOf usual).scenario.authority @?= BargainingGovernment moderate
    , testCase "a game from before the player chose the economics keeps its people" $ do
        let former = usual{doctrine = leaning 0, mainstream = False}
            zeros = "\"doctrine\":{\"budgetRule\":0,\"composure\":0,\"foresight\":0,\"riskPremium\":0,\"taxForesight\":0},"
            kept = without "\"mainstream\":false," (encodeSummary (summarise "旧作" former sample))
        assertBool (fromMisoString kept) (without zeros kept /= kept)
        fmap (.conditions) (decodeSummary (without zeros kept)) @?= Just former
    , testCase "what cannot be read is reported, and the rest is kept" $ do
        let good = encodeSummary summary
            shelf =
              [ ("1", "きょう", good)
              , ("2", "きょう", renamed "Ordinary" "Atlantis" good)
              , ("3", "きのう", renamed "\"format\":1" "\"format\":999" good)
              , ("4", "きのう", "{}")
              , ("5", "きのう", "not JSON")
              ]
                :: [(MisoString, MisoString, MisoString)]
        decodeShelf (encodePure shelf)
          @?= (["2", "3", "4", "5"], [Entry{key = "1", updated = "きょう", summary}])
        decodeShelf "" @?= ([], [])
        map (isNothing . decodeDetails) ["", "{}", "[]", T.take 500 `within` encodeDetails details]
          @?= replicate 4 True
    , testProperty "a copied game is short, and comes back whole" $ do
        choice <- anyChoice
        g <- anyGame choice
        let whole = detailsOf g
            entry = Entry{key = "12", updated = "きょう", summary = summarise "旧作" choice g}
            brief = encodeBrief entry whole
            pasted text =
              unpack
                ( "{\"game\":\"central-bank-simulator\",\"format\":1,\"games\":[{\"updated\":1,"
                    <> within (T.drop 1) text
                    <> "]}"
                )
        equal
          "parcel"
          (pasted brief)
          (Just (0, [Parcel{key = "12", updated = 1, summary = encodeSummary entry.summary, details = encodeDetails whole}]))
        -- A model with other figures would not find the same game.
        let other = encodeBrief entry whole{reports = fmap (\r -> r{inflation = r.inflation + 0.001}) whole.reports}
        equal "another model" (fmap fst (pasted other)) (Just 1)
    , testCase "a file gives back its games, and counts those that cannot be read" $ do
        let good = encodeSummary summary
            whole = encodeDetails details
            game :: MisoString -> MisoString -> MisoString -> Value
            game key s d =
              object ["key" .= key, "updated" .= (1.7e12 :: Double), "summary" .= s, "details" .= d]
            fileOf origin contents =
              encodePure (object ["game" .= (origin :: MisoString), "format" .= (1 :: Int), "games" .= contents])
            games =
              [ game "12" good whole
              , game "13" (renamed "Ordinary" "Atlantis" good) whole
              , game "14" good "{}"
              , game "current" good whole
              , object []
              ]
        unpack (fileOf "central-bank-simulator" games)
          @?= Just (4, [Parcel{key = "12", updated = 1.7e12, summary = good, details = whole}])
        unpack (fileOf "another-game" games) @?= Nothing
        map unpack ["", "[]", "{}", "not JSON"] @?= replicate 4 Nothing
    , testCase "forty years fit into a hundred kilobytes" $ do
        g <- playedFor (40 * 48) usual{surveying = minBound, tenured = Endless, fluctuating = False}
        let size = T.length (fromMisoString (encodeDetails (detailsOf g)))
        assertBool (show size) (size < 100000)
    ]
  where
    summary = summarise "旧作" usual sample
    details = detailsOf sample
    sample = either (error . show) (play 60) (begin (setupOf usual))
    playedFor n choice =
      either (assertFailure . show) (pure . play n) (begin (setupOf choice))
    f `within` x = ms (f (fromMisoString x :: T.Text)) :: MisoString
    renamed a b = within (T.replace a b)
    without a = renamed a ""
    equal name actual expected =
      assert
        ( P.eq
            P..$ (name, actual == expected)
            P..$ ("expected", True)
        )

-- | Changes the rate now and then.
play :: Int -> Game -> Game
play n start = foldl' move start [1 .. n]
  where
    move g i = case phase g of
      InMeeting _ ->
        decide
          ( if i `mod` 5 == 0
              then
                turn PolicyRate (2 + fromIntegral (i `mod` 3) / 4) (standing g)
              else standing g
          )
          g
      Underway -> advance g
      Reappointed _ -> stay g
      Over _ -> g

anyGame :: Choice -> Property Game
anyGame choice = do
  n <- gen (Gen.inRange (Range.inclusive (0, 300)))
  either (error . show) (pure . play n) (begin (setupOf choice))

anyChoice :: Property Choice
anyChoice = gen $ do
  venture <- oneOf
  mandate <- oneOf
  assignment <- among (assignmentsFor mandate)
  country <- among (countriesFor mandate)
  fluctuating <- oneOf
  eventful <- oneOf
  trading <- oneOf
  pressing <- oneOf
  learning <- oneOf
  honeymoon <- oneOf
  debatable <- oneOf
  gossiping <- oneOf
  organised <- oneOf
  mainstream <- oneOf
  taxForesight <- share
  riskPremium <- share
  budgetRule <- share
  composure <- share
  foresight <- share
  regime <- Gen.elem (Overthrowable :| [Unshakeable])
  tenured <- oneOf
  surveying <- oneOf
  seedNumber <- Gen.inRange (Range.inclusive (0, 999999999))
  pure Choice{doctrine = Doctrine{..}, ..}
  where
    oneOf :: (Enum a, Bounded a) => Gen.Gen a
    oneOf = among [minBound .. maxBound]
    among xs = maybe (error "nothing to choose") Gen.elem (NonEmpty.nonEmpty xs)
    share =
      (/ 10) . fromIntegral <$> Gen.inRange (Range.inclusive (0 :: Int, 10))
