module CentralBank.Web.ArchiveSpec (test_archive) where

import Data.Foldable (for_)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, isNothing)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import Miso.JSON (Value, encodePure, object, (.=))
import Miso.String (MisoString, fromMisoString, ms)
import Test.Falsify (Property, assert, gen)
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Predicate qualified as P
import Test.Falsify.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?), (@?=))

import CentralBank.Assignments (assignmentsFor)
import CentralBank.Countries (countriesFor)
import CentralBank.Economy (Regime (..), Snapshot (flow))
import CentralBank.Economy.Dynamics qualified as Dynamics (Flows (..))
import CentralBank.Economy.Params (Doctrine (..), leaning)
import CentralBank.Fiscal (Authority (..), moderate)
import CentralBank.Game hiding (Position (..))
import CentralBank.Keep qualified as Keep
import CentralBank.Replay (Course (..))
import CentralBank.Report (Report (..))
import CentralBank.Revival (Revival (..))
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
        let kept = decodeDetails (encodeDetails (detailsOf choice g))
        equal "details" kept (Just (detailsOf choice g))
        equal "game" (snd <$> (kept >>= reopen choice)) (Just g)
    , testProperty "a game that comes back from its JSON goes on as if nothing had happened" $ do
        choice <- anyChoice
        g <- anyGame choice
        let onwards = detailsOf choice . play 100
        case decodeDetails (encodeDetails (detailsOf choice g)) >>= reopen choice of
          Just (_, h) -> do
            equal "state" (onwards h).state (onwards g).state
            equal "statistics" (NonEmpty.head (onwards h).reports) (NonEmpty.head (onwards g).reports)
            equal "the truth is still known" (NonEmpty.toList (snapshots h)) (NonEmpty.toList (snapshots g))
          Nothing -> equal "reopened" False True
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
          Just d -> fmap fst (reopen usual d) @?= Just Completed
    , testCase "a game from before the polls were kept goes on, and then has them" $ do
        case decodeDetails (renamed "approval" "formerFigure" (encodeDetails details)) of
          Nothing -> assertFailure "the details cannot be read"
          Just d -> do
            fmap (.approval) d.reports @?= (Nothing <$ d.reports)
            fmap (isJust . (.approval) . latestReport . snd) (reopen usual d{state = Nothing}) @?= Just True
        assertBool "kept" (all (isJust . (.approval)) details.reports)
    , testCase "a game from another model goes on, too" $ do
        let how d = fst <$> reopen usual d
            stateless = details{state = Nothing}
            changed d = d{reports = fmap warmer d.reports}
            warmer x = x{inflation = x.inflation + 0.001}
            skipped d = d{course = d.course{decisions = []}}
        map how [details, changed details, skipped details] @?= replicate 3 (Just Intact)
        how stateless @?= Just Retraced
        map how [changed stateless, skipped stateless] @?= replicate 2 (Just Estimated)
        -- Nobody knows any more how a game went on that had already ended.
        let over = detailsOf usual (resign sample)
        how over @?= Just Retraced
        how (changed over) @?= Nothing
    , testCase "a state is added only if the old game is still the same" $ do
        let stateless = details{state = Nothing}
        strengthened usual stateless @?= Just details
        strengthened usual details @?= Nothing
        strengthened usual stateless{reports = fmap (\x -> x{inflation = x.inflation + 0.001}) details.reports}
          @?= Nothing
    , testGroup
        "games of every released version go on"
        [ testCase (version <> "/" <> name) $ do
            contents <- T.lines <$> T.readFile ("test/saves/" <> version <> "/" <> name <> ".json")
            case contents of
              [s, d]
                | Just old <- decodeSummary (ms s)
                , Just former <- decodeDetails (ms d) ->
                    case reopen old.conditions former of
                      Nothing -> assertFailure "cannot be reopened"
                      Just (how, g) -> do
                        -- Since 2027 the state is kept, which needs no guesses.
                        isJust former.state @?= (version /= "2026-12")
                        (how == Intact) @?= isJust former.state
                        elapsed g @?= former.course.tick
                        abs ((latestReport g).trust - (NonEmpty.head former.reports).trust) < 1e-4
                          @? "trust"
                        -- It can also do without whatever a later version may not know.
                        for_ [Nothing, Just (Keep.Record (Map.singleton "version" (Keep.Number 1)))] \state ->
                          isJust (reopen old.conditions former{state, reports = fmap (\x -> x{inflation = x.inflation + 0.001}) former.reports})
                            @? "estimated"
              _ -> assertFailure "cannot be read"
        | version <- ["2026-12", "2027-01"]
        , name <- ["independent", "council", "government", "scenario"]
        ]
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
        let whole = detailsOf choice g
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
        -- A model with other figures does not find the same game, but what there is remains.
        let warmer = fmap (\r -> r{inflation = r.inflation + 0.001}) whole.reports
            arrived = case pasted (encodeBrief entry whole{reports = warmer}) of
              Just (_, [p]) -> decodeDetails p.details
              _ -> Nothing
        equal "statistics" ((.reports) <$> arrived) (Just (NonEmpty.head warmer :| []))
        equal "decisions" ((.course) <$> arrived) (Just whole.course)
        case (phase g, arrived >>= reopen choice) of
          (Over _, _) -> pure ()
          (_, Just (Intact, h)) ->
            equal
              "nearly the same truth"
              (abs ((NonEmpty.head (snapshots h)).flow.inflation - (NonEmpty.head (snapshots g)).flow.inflation) < 1e-3)
              True
          (_, other) -> equal "revival" (fst <$> other) (Just Intact)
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
        let size = T.length (fromMisoString (encodeDetails (detailsOf usual g)))
        assertBool (show size) (size < 100000)
    ]
  where
    summary = summarise "旧作" usual sample
    details = detailsOf usual sample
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
