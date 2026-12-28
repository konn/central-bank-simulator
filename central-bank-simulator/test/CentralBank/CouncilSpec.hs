module CentralBank.CouncilSpec (test_council) where

import Data.Foldable (toList)
import Data.Functor.Identity (runIdentity)
import Data.List (sortOn, unfoldr)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust, isNothing)
import Data.MonadicStreamFunction (embed)
import Test.Falsify (Property, discard, gen)
import Test.Falsify.Generator qualified as Gen
import Test.Falsify.Range qualified as Range
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.Falsify (testProperty)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))

import CentralBank.Arbitrary
import CentralBank.Assignments (Assignment (..), assign)
import CentralBank.Council
import CentralBank.Countries
import CentralBank.Disturbance (ordinary)
import CentralBank.Economy
import CentralBank.Economy.Dynamics
  ( Inputs (..)
  , PolicyInput (..)
  , neutralPolicy
  )
import CentralBank.Economy.Params (Doctrine (..), Params (..))
import CentralBank.Fiscal
import CentralBank.Game
import CentralBank.Random (Seed (..))
import CentralBank.Report (Alarm (..), Event (..), Report (..))
import CentralBank.Simulation hiding (Blunder (..))
import CentralBank.Survey (Precision (..))

test_council :: TestTree
test_council =
  testGroup
    "CentralBank.Council"
    [ testProperty "a government asks for a moderate change that the governor can make" $ do
        (party, voting, book, policy) <- anyWish
        case demandOf party voting book policy of
          Nothing -> discard
          Just (claim, level) -> do
            let now = settingOf claim policy
                wanted = settingOf claim (obeying (pending claim now level) policy)
            check "possible" (level >= if isRate claim then -0.02 else 0)
            check "different" (abs (level - now) >= 0.0075 - 1e-9)
            check "moderate" (not (isRate claim) || abs (level - now) <= 0.0225)
            check "obeyed" (wanted == level && compliance (pending claim now level) wanted == 1)
    , testProperty "only the austere ask for higher rates, and only they never ask for lower ones" $ do
        (party, voting, book, policy) <- anyWish
        let claim = fst <$> demandOf party voting book policy
        check "higher" (claim /= Just HigherRate || party == Austerians)
        check "lower" (claim /= Just LowerRate || party /= Austerians)
    , testCase "centrists want something only before an election" $ do
        fmap fst (demandOf Centrists True 0.03 neutralPolicy) @?= Just LowerRate
        demandOf Centrists False 0 neutralPolicy @?= Nothing
    , testCase "to comply earns favours, and to refuse costs them, less so for a trusted governor" $ do
        let after trust rate = (.favour) (fst (sitting trust rate False))
        assertBool "complied" (after 0.6 0.01 > 0.1)
        assertBool "refused" (after 0.6 0.03 < -0.1)
        assertBool "half" (after 0.6 0.02 > after 0.6 0.03 && after 0.6 0.02 < after 0.6 0.01)
        assertBool "trusted" (after 0.8 0.03 > after 0.4 0.03)
    , testCase "a broken promise costs much, and there is no other bargain" $ do
        let (honest, _) = sitting 0.6 0.03 False
            (liar, turns) = sitting 0.6 0.03 True
        assertBool "favour" (liar.favour < honest.favour - 0.25)
        assertBool "independence" (liar.independence < honest.independence - 0.1)
        assertBool "news" (PromiseBroken `elem` turns)
        liar.spurned @?= True
        let again = promise 90 liar{demand = Just (pending LowerRate 0.03 0.01){since = 90}}
        fmap (.promised) again.demand @?= Just False
    , testCase "a promise that is kept is treated like any other compliance" $
        fst (sitting 0.6 0.01 True) @?= fst (sitting 0.6 0.01 False)
    , testCase "to obey costs independence only if it contradicts the textbook" $ do
        let after book = (fst (sittingWith book 0.6 0.01 False)).independence
        after 0.01 @?= 1
        assertBool "folly" (after 0.04 < 0.8)
    , testCase "nobody minds what at least one school of economists can defend" $ do
        let after band = (fst (sittingWithin band 0.02 0.6 0.01 False)).independence
        after Band{lower = 0.01, upper = 0.05} @?= 1
        after Band{lower = 0.02, upper = 0.02} @?= after Band{lower = 0.02, upper = 0.06}
        assertBool "beyond" (after Band{lower = 0.02, upper = 0.06} < 1)
    , testProperty "the band has room for every school, and is widest when prices and jobs disagree" $ do
        inflation <- gen (between (-0.05) 0.3)
        jobless <- gen (between 0.01 0.2)
        let band = bookBand True inflation jobless
            only = bookBand False inflation jobless
            book = bookRate inflation jobless
            width x = x.upper - x.lower
        check "schools" (and [band.lower < rate && rate < band.upper | school <- [minBound .. maxBound], let rate = bookRateOf school inflation jobless])
        check "only one" (only == Band{lower = book, upper = book})
        check "no news" (abs (width (bookBand True 0.02 0.05) - 0.01) < 1e-9)
        check "disagreement" (width (bookBand True 0.04 0.08) > width (bookBand True 0.04 0.02))
    , testCase "a new government distrusts the friends of the old one, and judges no old demand" $ do
        let old = strangers{favour = 0.5, demand = Just (pending LowerRate 0.03 0.01), spurned = True}
            (new, turns) = proceed (moment 60){elected = True, party = Centrists, voting = False} old
        assertBool "distrust" (new.favour < -0.1 && new.favour > -0.16)
        (new.demand, new.spurned, turns) @?= (Nothing, False, [])
    , testCase "a new government is popular in bad times, but not for long" $ do
        let bad = (moment 60){risk = 0.72, party = Centrists, voting = False}
            start = fst (proceed bad{elected = True} strangers)
            later years =
              iterate (fst . proceed bad) start !! (years * stepsPerYear `div` 2)
            support = approval 0.72
            seasoned = support strangers
        assertBool "without blame" (abs (support start - approval usualTurnover start) < 1e-9)
        assertBool "half a year" (support (later 1) > 0.35 && support (later 1) < 0.45)
        assertBool "a year" (support (later 2) > 0.25 && support (later 2) < 0.35)
        assertBool "the next election" (support (later 4) < seasoned + 0.04)
        assertBool "unless people never spare it" (abs (support (fst (proceed bad{elected = True, honeymoon = False} strangers)) - seasoned) < 1e-9)
        assertBool "never below" (support (later 20) >= seasoned)
    , testCase "in good times it makes no difference how new a government is" $
        approval usualTurnover strangers{grace = 1} @?= approval usualTurnover strangers
    , testCase "the demands of a new government weigh more than those of a discredited one" $ do
        let bad = (moment 60){risk = 0.72, elected = True, party = Builders}
            weightIn r = (.weight) <$> (r.demand :: Maybe Demand)
            new = weightIn (fst (proceed bad strangers))
            old = weightIn (fst (proceed (moment 90){risk = 0.72, party = Builders} strangers))
        assertBool "asks" (new /= Nothing && old /= Nothing)
        assertBool "heavier" (new > fmap (* 2) old)
    , testProperty "relations stay in range, whatever the governor does" $ do
        course <- anyCourse
        let every p = all (maybe True p . relations) course
        check "favour" (every (\r -> abs r.favour <= 1))
        check "independence" (every (\r -> r.independence >= 0 && r.independence <= 1))
        let talk p = every (maybe True p . (.rumour))
        check "opinions are divided" (talk (\x -> x.doubters >= 0 && x.doubters < 1))
        check "stake" (talk (\x -> x.stake >= 0 && x.stake <= 1))
        check "memory" (talk (\x -> abs x.obedience <= 1 && x.defiance >= 0 && x.defiance <= 1))
        check "regard" (every ((\x -> x >= 0.6 && x <= 1) . (.regard) . rapportOf))
    , testCase "people argue about motives only in games that have this" $ do
        let gossips f = fmap (isJust . (.rumour)) . relations <$> begin (Setup (f (bargaining (sandbox Ordinary CentralBankWithInfluence ordinary Overthrowable))) (Seed 1) Terms Exact)
        gossips id @?= Right (Just False)
        gossips gossipy @?= Right (Just True)
        -- The demand contradicts every economist, but the old rule has no talk about it.
        let r = fst (sitting 0.6 0.01 False)
        (r.rumour, (rapportOf r).regard) @?= (Nothing, 1)
    , testCase "to swerve looks worse than to stay, and worse than to follow the statistics" $ do
        let swerve = obedienceOf (talkedOf calmYear)
            keep = obedienceOf (talkedOf calmYear{rateThen = 0.01, gapThen = -0.02})
            follow = obedienceOf (talkedOf calmYear{bookNow = 0.01, bandNow = Band{lower = 0, upper = 0.04}})
        assertBool (show (swerve, keep, follow)) (swerve > keep + 0.2 && swerve > follow + 0.2)
    , testCase "whoever refuses is hardly suspected" $ do
        let doubted year = maybe 0 (.doubters) (talkedOf year).rumour
            refusal = calmYear{rateNow = 0.03}
        assertBool "refusal" (doubted refusal < 0.15)
        assertBool "obedience" (doubted calmYear > doubted refusal + 0.1)
        assertBool "kept" ((talkedOf refusal).independence > 0.99)
    , testCase "the same policy looks worse if prices rise afterwards, or if people are in a bad mood" $ do
        let after y = (yearsLater y (talkedOf calmYear)).independence
            good = after calmYear
            bad = after calmYear{prices = 0.08}
            sullen = after calmYear{temper = 1.5}
        assertBool (show (good, bad, sullen)) (bad < good - 0.05 && sullen < good - 0.05)
    , testCase "people forgive more to a governor who follows a popular government, but not much folly" $ do
        let folly risk = (talkedOf calmYear{bookNow = 0.05, bandNow = Band{lower = 0.045, upper = 0.055}, gapThen = -0.02, turnover = risk}).independence
            loss = 1 - folly 0.2
            harsh = 1 - folly 0.75
        assertBool (show (loss, harsh)) (loss < harsh && loss > 0.7 * harsh)
    , testProperty "a doubtful reputation makes reappointment less likely, never more" $ do
        g <- anyGame
        trust <- gen (between 0 1)
        [low, high] <- sortOn id <$> gen (Gen.list (Range.constant 2) (between 0 1))
        let chance independence = renewalChance (rapportOf strangers{independence, rumour = Just unsuspected}) (latestReport g){trust, alarm = Quiet}
        check "order" (chance low <= chance high)
        check "spotless" (chance 1 == renewalChance unattached (latestReport g){trust, alarm = Quiet})
    , testProperty "time stops for every demand, and the council meets before the budget" $ do
        course <- anyCourse
        -- As soon as they are made, so before the player has answered.
        let demands = [(g, d) | (before, g) <- zip course (drop 1 course), elapsed before < elapsed g, Just d <- [relations g >>= (.demand)], d.since == elapsed g]
        check "meeting" (and [isMeeting g | (g, _) <- demands])
        check "deadline" (and [budgetCouncil d.due && d.due - d.since >= stepsPerYear `div` 2 | (_, d) <- demands])
    , testProperty "every demand is judged once, unless the government changes" $ do
        course <- anyCourse
        let events = [x.event | x <- sortOn (.time) (news (last course))]
            judged = \case
              Negotiated (Complied _) -> True
              Negotiated (Defied _) -> True
              _ -> False
            follow _ [] = True
            follow waiting (e : rest) = case e of
              Negotiated (Demanded _) -> not waiting && follow True rest
              GovernmentFormed _ -> follow False rest
              _
                | judged e -> waiting && follow False rest
                | otherwise -> follow waiting rest
        check "in turn" (follow False events)
    , testProperty "without relations, a bargaining government is a persuadable one" $ do
        scenario <- gen genScenario
        moves <- gen genMoves
        mind <- gen genTemperament
        seed <- gen (Gen.inRange (Range.inclusive (0, 1000)))
        let course authority =
              either
                (const [])
                id
                (play scenario{authority} (Seed seed) (halfYearly moves) 6)
        check "same" (course (BargainingGovernment mind) == course (PersuadableGovernment mind))
    , testProperty "nobody cares about independence unless people look ahead" $ do
        scenario <- gen genScenario
        repute <- gen (between 0 1)
        move <- gen genInputs
        let blind = scenario{params = q{doctrine = q.doctrine{foresight = 0}}}
            q = scenario.params
            course x =
              case negotiate blind (Seed 1) of
                Left _ -> []
                Right machine ->
                  [ (y.state, y.flow)
                  | World{outcome = Running y} <-
                      runIdentity (embed machine (replicate 300 (Action move.policy move.fiscal silent, unattached{repute = x})))
                  ]
        check "same" (course 1 == course repute)
    , testProperty "the government only tips the balance at the end of a term" $ do
        g <- anyGame
        level <- gen (between 0 1)
        credit <- gen (between (-1) 1)
        let chance c trust alarm = renewalChance unattached{credit = c} (latestReport g){trust, alarm}
        check "a probability" (let p = chance credit level Quiet in p >= 0 && p <= 1)
        check "favours help" (chance (abs credit) level Quiet >= chance 0 level Quiet)
        check "trust prevails" (chance credit 0.8 Quiet == 1)
        check "emergency" (chance credit level Emergency == 0)
    , testProperty "the polls ask about governments that bargain, and about no others" $ do
        g <- anyGame
        n <- gen (Gen.inRange (Range.inclusive (0, 200 :: Int)))
        let polls = map (.approval) (toList (history (iterate onward g !! n)))
        check "all or none" (all ((== isJust (relations g)) . isJust) polls)
        check "shares" (and [p >= 0 && p <= 0.65 | Just p <- polls])
    , testCase "the polls remember that a new government was welcome in a wrecked country" $ do
        let world seed =
              begin . (\x -> Setup x (Seed seed) Endless Exact) . welcoming . bargaining $
                assign RunawayInflation CentralBankWithInfluence (Seed seed)
            polls g =
              [ (before, after)
              | (new, old) <- zip (toList (history g)) (drop 1 (toList (history g)))
              , or [n.time == new.time | n <- news g, GovernmentFormed _ <- [n.event]]
              , new.time > 0
              , Just after <- [new.approval]
              , Just before <- [old.approval]
              ]
            changes = concat [polls (iterate onward g !! 400) | Right g <- map world [1 .. 6]]
        assertBool "governments change" (length changes >= 3)
        assertBool "some were unpopular" (any ((< 0.4) . fst) changes)
        assertBool (show changes) (all ((> 0.55) . snd) changes)
    , testCase "only a bargaining government has relations with the governor" $ do
        let with x = relations <$> begin (Setup x (Seed 1) Terms Exact)
            country mandate = sandbox Ordinary mandate ordinary Overthrowable
        [fmap isNothing (with x) | x <- [country CentralBankOnly, country CentralBankWithInfluence, bargaining (country CentralBankWithInfluence), country WholeGovernment, bargaining (country WholeGovernment)]]
          @?= map Right [True, True, False, True, True]
    ]
  where
    isRate = (`elem` [LowerRate, HigherRate])
    pending claim before level =
      Demand
        { claim
        , before
        , level
        , weight = 0.8
        , since = 42
        , due = 90
        , promised = False
        , instants = 0
        , totalSetting = 0
        , totalExcess = 0
        , rateBefore = 0.03
        , gapBefore = 0
        , totalRate = 0
        , totalGap = 0
        , totalTilt = 0
        }
    moment = momentOf 0.02 0
    momentOf inflation mood tick =
      Moment
        { tick
        , party = Builders
        , elected = False
        , honeymoon = True
        , voting = False
        , policy = neutralPolicy
        , book = 0.03
        , band = bookBand False 0.02 0.05
        , trust = 0.6
        , risk = usualTurnover
        , inflation
        , unemployment = 0.05
        , mood
        , conceded = 0
        }
    -- A whole year in which the government wants 1% instead of 3%.
    sitting = sittingWith 0.02
    sittingWith book = sittingWithin Band{lower = book, upper = book} book
    sittingWithin band book trust rate promised =
      foldl'
        step
        (strangers{demand = Just (pending LowerRate 0.03 0.01){promised}}, [])
        [43 .. 90]
      where
        step (r, _) tick =
          proceed (moment tick){book, band, trust, policy = at rate} r
    -- The same year in a country whose people argue about motives.
    talkedOf y =
      foldl'
        (\r tick -> fst (proceed (yearly y tick) r))
        strangers
          { demand =
              Just
                (pending LowerRate 0.03 0.01)
                  { rateBefore = y.rateThen
                  , gapBefore = y.gapThen
                  }
          , rumour = Just unsuspected
          }
        [43 .. 90]
    yearly y tick =
      (momentOf y.prices y.temper tick)
        { book = y.bookNow
        , band = y.bandNow
        , policy = at y.rateNow
        , risk = y.turnover
        }
    -- Without any new demand.
    yearsLater y r =
      foldl'
        (\x tick -> fst (proceed (yearly y tick) x{demand = Nothing}))
        r
        [91 .. 90 + 2 * stepsPerYear]
    obedienceOf r = maybe 0 (.obedience) r.rumour
    at :: Double -> PolicyInput
    at rate = turnedTo rate neutralPolicy
      where
        turnedTo policyRate PolicyInput{policyRate = _, ..} = PolicyInput{..}

-- | A year in which the government demands 1% instead of 3%.
data Year = Year
  { rateThen, gapThen :: Double
    -- ^ The policy rate when it was demanded, and how far it was above the 'bookRate'.
  , bookNow, rateNow :: Double
  , bandNow :: Band
  , turnover :: Double
  , prices :: Double
    -- ^ Inflation.
  , temper :: Double
    -- ^ How suspicious people are.
  }

-- | The governor obeys at once, for no other reason, but some economists would agree.
calmYear :: Year
calmYear =
  Year
    { rateThen = 0.03
    , gapThen = 0
    , bookNow = 0.03
    , rateNow = 0.01
    , bandNow = Band{lower = 0.01, upper = 0.05}
    , turnover = usualTurnover
    , prices = 0.02
    , temper = 0
    }

-- | Changes nothing, whatever happens.
onward :: Game -> Game
onward g = case phase g of
  InMeeting _ -> advance (decide (standing g) g)
  Reappointed _ -> stay g
  _ -> advance g

isMeeting :: Game -> Bool
isMeeting g = case phase g of
  InMeeting _ -> True
  _ -> False

anyWish :: Property (Party, Bool, Double, PolicyInput)
anyWish = do
  party <- gen (Gen.elem (minBound :| [succ minBound .. maxBound]))
  voting <- gen (Gen.elem (False :| [True]))
  book <- gen (between (-0.1) 0.2)
  x <- gen genInputs
  pure (party, voting, book, x.policy)

anyGame :: Property Game
anyGame = do
  scenario <- gen genScenario
  mind <- gen genTemperament
  seed <- gen (Gen.inRange (Range.inclusive (0, 1000000)))
  case begin
    ( Setup
        scenario{authority = BargainingGovernment mind}
        (Seed seed)
        Endless
        Surveyed
    ) of
    Right g | isMeeting g -> pure g
    _ -> discard

-- | Six years of a governor who sometimes does what is asked, and sometimes promises to.
anyCourse :: Property [Game]
anyCourse = do
  g <- anyGame
  moves <- gen genMoves
  habits <-
    gen (Gen.list (Range.constant 41) (Gen.elem (0 :| [1, 2, 3 :: Int])))
  let turn (n, x) = case phase x of
        InMeeting _ -> decide (choice (cycle (zip moves habits) !! n) x) x
        _ -> advance x
      choice (move, habit) x =
        Action
          { policy = case relations x >>= (.demand) of
              Just d | odd habit -> obeying d move.policy
              _ -> move.policy
          , wishes = move.fiscal
          , appeal = (appealing move.fiscal){pledging = habit >= 2}
          }
      later (n, x)
        | elapsed x >= 6 * stepsPerYear = Nothing
        | Over _ <- phase x = Nothing
        | otherwise = Just (n + 1, turn (n, x))
  pure (unfoldr (fmap (\y -> (snd y, later y))) (Just (0, g)))
