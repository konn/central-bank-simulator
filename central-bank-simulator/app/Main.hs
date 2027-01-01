{- | Reproduces the experiments of docs/DESIGN.md §6.

Usage: @central-bank-simulator [assignments|difficulty|council|situations|incidents|levers|parties|governance|survival|waves|powers|doctrine|revival]@.
Without an argument, everything is printed. After @assignments@, @difficulty@, @council@, @waves@, @powers@, @doctrine@ and @revival@, names of countries may follow.
-}
module Main (main) where

import Data.List (find, sort, unfoldr)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (fromMaybe, isNothing)
import System.Environment (getArgs)
import System.Random.SplitMix (mkSMGen, nextDouble)
import Text.Printf (printf)

import CentralBank.Assignments
import CentralBank.Council
import CentralBank.Countries
import CentralBank.Disturbance
import CentralBank.Economy
import CentralBank.Economy.Dynamics hiding (Demand)
import CentralBank.Economy.Params
import CentralBank.Economy.State (State (..))
import CentralBank.Estimate (undisturbed)
import CentralBank.Fiscal hiding (govern)
import CentralBank.Game hiding (snapshots)
import CentralBank.Game qualified as Game
import CentralBank.Random (Seed (..))
import CentralBank.Replay (courseOf)
import CentralBank.Report (Event (..), Report (..), happenings)
import CentralBank.Revival
import CentralBank.Scenarios
import CentralBank.Simulation
import CentralBank.Survey (Precision (..))
import CentralBank.Wages (momentumOf)

main :: IO ()
main =
  getArgs >>= \case
    [] ->
      assignments []
        >> difficulty []
        >> council []
        >> situations
        >> incidents
        >> levers
        >> parties
        >> governance
        >> survival
        >> waves Nothing CentralBankOnly []
        >> waves Nothing WholeGovernment []
        >> doctrines []
        >> revivals []
    "assignments" : names -> assignments names
    "difficulty" : names -> difficulty names
    "council" : names -> council names
    "waves" : names -> waves Nothing CentralBankOnly names
    "powers" : names -> waves Nothing WholeGovernment names
    "doctrine" : names -> doctrines names
    "revival" : names -> revivals names
    ["situations"] -> situations
    ["incidents"] -> incidents
    ["levers"] -> levers
    ["parties"] -> parties
    ["governance"] -> governance
    ["survival"] -> survival
    _ ->
      putStrLn
        "usage: central-bank-simulator [assignments|difficulty|council|situations|incidents|levers|parties|governance|survival|waves|powers|doctrine|revival]"

-- | A run, reduced to its snapshots and how it ended.
data Run = Run{snapshots :: [Snapshot], ending :: Maybe (Double, Collapse)}

run :: Scenario -> Strategy -> Double -> Run
run = runFrom (Seed 42)

runFrom :: Seed -> Scenario -> Strategy -> Double -> Run
runFrom seed scenario strategy years =
  case play scenario seed strategy years of
    Left problem -> error ("invalid scenario: " <> show problem)
    Right outcomes ->
      Run
        { snapshots = [x | Running x <- outcomes]
        , ending = case [(x.time, why) | Collapsed why x <- outcomes] of
            found : _ -> Just found
            [] -> Nothing
        }

report :: String -> Scenario -> Strategy -> Double -> [Double] -> IO ()
report name scenario strategy years moments = do
  let result = run scenario strategy years
      xs = result.snapshots
  printf
    "%s: gap min %.2f max %.2f | capital min %.2f | credit min %.2f | unrest max %.2f | error %.0e | %s\n"
    name
    (100 * minimum (map outputGap xs))
    (100 * maximum (map outputGap xs))
    (100 * minimum (map capitalAdequacy xs))
    (minimum [x.flow.creditSupply | x <- xs])
    (maximum (map unrest xs))
    ( maximum
        [ max (abs (balanceSheetError x)) (abs (sectoralBalanceError x))
        | x <- xs
        ]
    )
    ( maybe
        "survives"
        (\(t, why) -> printf "%s at %.2f" (show why) t)
        result.ending
    )
  mapM_ line [x | t <- moments, Just x <- [find (\x -> x.time >= t - 1e-9) xs]]
  where
    line x =
      printf
        "   t%5.1f  gap %6.2f  inflation %6.2f  prices %6.1f  debt %6.1f  interest %5.2f  trust %.2f  unrest %.2f\n"
        x.time
        (100 * outputGap x)
        (100 * x.flow.inflation)
        (100 * x.state.priceLevel / exp (inflationTarget * x.time))
        (100 * publicDebtRatio x)
        (100 * x.flow.publicInterest / x.flow.nominalOutput)
        x.flow.trust
        (unrest x)

{- | How often a governor who follows the rule of thumb stays in office for two terms,
with and without the escalation of events, and if experience changes the country. This is the yardstick for the difficulty.
-}
difficulty :: [String] -> IO ()
difficulty names =
  sequence_
    [ printf
        "%-20s %-10s lost %3d of %d; two terms %3.0f%%; bubbles %.1f; lowest capital %4.1f%%; worst jobless %4.1f%%; news %s; habits %s\n"
        name
        events
        (length [() | r <- runs, defeated r])
        (length runs)
        ( 100
            * mean
              [if defeated r then 0 else renewal 5 r * renewal 10 r | r <- runs]
        )
        (mean [fromIntegral (bursts r) | r <- runs])
        (100 * median [minimum (map capitalAdequacy (inOffice r)) | r <- runs])
        (100 * median [maximum (map unemployment (inOffice r)) | r <- runs])
        ( unwords
            [ printf
                "%.1f"
                ( mean
                    [ fromIntegral (length (filter (== (habit, up)) (shifts r)))
                    | r <- runs
                    ]
                )
            | habit <- [minBound .. maxBound]
            , up <- [True, False]
            ]
        )
        ( unwords
            [ printf
                "%+.2f"
                ( mean
                    [ degreeOf habit (last (inOffice r)).inputs.habits
                    | r <- runs
                    , not (null (inOffice r))
                    ]
                )
            | habit <- [minBound .. maxBound]
            ]
        )
    | (name, world) <- worlds
    , null names || name `elem` names
    , (events, scaled, taught) <-
        [ ("plain", uneventful, id)
        , ("eventful", id, id)
        , ("learning", id, learning)
        ]
          :: [(String, Volatility -> Volatility, Scenario -> Scenario)]
    , let runs =
            [ either
                (error . show)
                id
                ( play
                    x
                    (Seed n)
                    (succeeding x ruleOfThumb)
                    (10 + fromIntegral x.priorYears)
                )
            | n <- [1 .. 60]
            , let y = world (Seed n)
                  x = taught y{volatility = scaled y.volatility}
            ]
    ]
  where
    worlds =
      [ ( show country
        , const
            (trading (sandbox country CentralBankOnly ordinary Overthrowable))
        )
      | country <- [minBound .. maxBound]
      ]
        <> [ (show what, assign what CentralBankOnly)
           | what <- [minBound .. maxBound]
           ]
    shifts r =
      [ (habit, up)
      | (x, y) <- zip (inOffice r) (drop 1 (inOffice r))
      , Changed habit up <- happenings (IndependentGovernment moderate) [] x y
      ]
    defeated r = not (null [() | Collapsed _ _ <- r])
    inOffice r = [x | Running x <- r, x.time >= 0]
    renewal t r =
      case [x | x <- inOffice r, x.time >= t - 1e-6] of
        x : _
          | unrest x < 0.6 -> min 1 (x.flow.trust / 0.8)
        _ -> 0 :: Double
    -- Only a burst makes firms this gloomy.
    bursts r =
      length
        [ ()
        | (x, y) <- zip (inOffice r) (drop 1 (inOffice r))
        , y.inputs.disturbance.exuberance
            < x.inputs.disturbance.exuberance - 0.4
        ]
    mean xs = sum xs / fromIntegral (length xs) :: Double
    median xs = sort xs !! (length xs `div` 2)

-- | How hard the countries of the sandbox are, by how far people follow standard economics.
doctrines :: [String] -> IO ()
doctrines names =
  sequence_
    [ printf "%s, following standard economics by %.1f\n" (show mandate) degree
        >> waves (Just degree) mandate names
    | mandate <- [CentralBankOnly, WholeGovernment]
    , degree <- [0, 0.5, 0.7, 1]
    ]

{- | How far waves of wage demands (§5.21) come within ten years, and how likely two full
terms are, by how the governor reacts. Those who react know the true strength of the wave.
A governor with the powers of the government may use the budget, too.

With a degree of following standard economics, only the countries of the sandbox are tried,
always with waves. Without one, they behave as MMT says.
-}
waves :: Maybe Double -> Mandate -> [String] -> IO ()
waves degree mandate names =
  sequence_
    [ printf
        "%-20s %-8s %-5s lost %2d of %d; two terms %3.0f%%; signs %.1f; spread %3.0f%%; raged %3.0f%%; still on %3.0f%%; inflation %4.1f%%; jobless %4.1f%%\n"
        name
        habit
        (if organised then "waves" else "none")
        (length (filter defeated runs))
        (length runs)
        ( 100
            * mean
              [if defeated r then 0 else renewal 5 r * renewal 10 r | r <- runs]
        )
        (mean [fromIntegral (length (signs r)) | r <- runs])
        (share (any ((> 0.2) . momentum) . inOffice) runs)
        (share (any ((> 0.6) . momentum) . inOffice) runs)
        (share (any ((> 0.2) . momentum) . take 1 . reverse . inOffice) runs)
        (100 * mean [mean (map (.flow.inflation) (inOffice r)) | r <- runs])
        (100 * mean [mean (map unemployment (inOffice r)) | r <- runs])
    | (name, world) <- worlds
    , null names || name `elem` names
    , (habit, strategy) <-
        habits <> (if mandate == WholeGovernment then budgets else [])
    , organised <- [False | isNothing degree] <> [True]
    , let runs =
            [ either
                (error . show)
                id
                ( play
                    x
                    (Seed n)
                    (succeeding x strategy)
                    (10 + fromIntegral x.priorYears)
                )
            | n <- [1 .. 60]
            , let x =
                    (if organised then organising else id)
                      (learning (world (Seed n)))
            ]
    ]
  where
    worlds =
      [ ( show country
        , const
            . maybe id (following . leaning) degree
            $ trading (sandbox country mandate ordinary Overthrowable)
        )
      | country <- countriesFor mandate
      ]
        <> [ (show what, assign what mandate)
           | isNothing degree
           , what <- assignmentsFor mandate
           ]
    habits =
      [ ("steady", steady)
      , ("rule", ruleOfThumb)
      , ("early", raising 0.1 0.015)
      , ("late", raising 0.6 0.05)
      , ("textbook", textbook)
      , ("restore", restoring)
      ]
        :: [(String, Strategy)]
    budgets =
      [ ("rule+jobs", \cal now seen -> hiring (ruleOfThumb cal now seen))
      , ("rule+all", \cal now seen -> spending seen (ruleOfThumb cal now seen))
      , ("book+jobs", \cal now seen -> hiring (textbook cal now seen))
      ]
        :: [(String, Strategy)]
    textbook cal now seen =
      rated
        (\x _ -> bookRate x.flow.inflation (unemployment x))
        seen
        (ruleOfThumb cal now seen)
    -- Public work for everybody who looks for it.
    hiring = budgeting 0
    budgeting more action =
      Action
        { policy = action.policy
        , wishes = planned action.wishes
        , appeal = action.appeal
        }
      where
        planned FiscalInput{spendingShare = usual, jobGuarantee = _, ..} =
          FiscalInput
            { spendingShare = max 0.15 (min 0.28 (usual + more))
            , jobGuarantee = 1
            , ..
            }
    -- Also spend more while people are out of work, and less while prices rise.
    spending seen action = case seen of
      Nothing -> hiring action
      Just x ->
        budgeting
          ( 0.5 * max 0 (normalEmployment - x.flow.employmentRate)
              - 0.5 * max 0 (x.flow.inflation - 0.04)
          )
          action
    -- Raise the policy rate by so much while the wave is stronger than that.
    raising level amount cal now seen =
      rated
        (\x rate -> if momentum x > level then rate + amount else rate)
        seen
        (ruleOfThumb cal now seen)
    -- What suits countries in a crisis of prices or the currency (§6.7).
    restoring cal now seen =
      let action =
            rated
              ( \x _ ->
                  max (-0.01) $
                    0.03
                      + 2.5 * (x.state.expectedInflation - 0.02)
                      - max 0 (unemployment x - 0.06)
              )
              seen
              (ruleOfThumb cal now seen)
          scarce x = x.state.foreignReserves < 0.15 * x.flow.nominalOutput
          policy =
            action.policy
              { emergencyLending = 1
              , intervention = if maybe False scarce seen then 0.03 else 0
              }
       in Action{policy, wishes = action.wishes, appeal = action.appeal}
    rated f seen action = case seen of
      Nothing -> action
      Just x ->
        let policy =
              setRate
                (max (-0.02) (min 0.2 (f x action.policy.policyRate)))
                action.policy
         in Action{policy, wishes = action.wishes, appeal = action.appeal}
    setRate policyRate PolicyInput{policyRate = _, ..} = PolicyInput{..}
    momentum x = momentumOf x.inputs.disturbance
    signs r =
      [ ()
      | (x, y) <- zip (inOffice r) (drop 1 (inOffice r))
      , momentum x <= 0
      , momentum y > 0
      ]
    defeated r = not (null [() | Collapsed _ _ <- r])
    inOffice r = [x | Running x <- r, x.time >= 0]
    renewal t r =
      case [x | x <- inOffice r, x.time >= t - 1e-6] of
        x : _
          | unrest x < 0.6 -> min 1 (x.flow.trust / 0.8)
        _ -> 0 :: Double
    share f runs = 100 * mean [if f r then 1 else 0 | r <- runs]
    mean xs = sum xs / fromIntegral (length xs) :: Double

{- | How governors fare who follow the rule of thumb, but treat the demands of the
government (§5.19) differently: the chance of two full terms, how they stand after ten
years, and how often their independence was ever in doubt, without and with waves of
wage demands (§5.21).
-}
revivals :: [String] -> IO ()
revivals names =
  sequence_
    [ do
        printf
          "%-17s %-12s revived %2d of %2d |"
          name
          (show mandate)
          (length pairs)
          (length games)
        sequence_
          [ printf
              " %s %5.1f"
              label
              (100 * median [abs (f x - f y) | (_, x, y) <- pairs])
          | (label, f) <- figures
          ]
        putStr " | a year later"
        sequence_
          [ printf
              " %s %5.1f"
              label
              ( 100
                  * median
                    [abs (f (ahead g x) - f (ahead g y)) | (g, x, y) <- pairs]
              )
          | (label, f) <- take 4 figures
          ]
        putStrLn ""
    | (name, world) <- worlds
    , null names || name `elem` names
    , mandate <- [CentralBankOnly, WholeGovernment]
    , let games =
            [ g
            | n <- [1 .. 16]
            , Just g <- [reign (setupFor world mandate (Seed n))]
            ]
          pairs =
            [ (g, present g, present h)
            | g <- games
            , Just (_, h) <- [revive (setup g) (factsOf g) Nothing]
            ]
    ]
  where
    worlds =
      [ ( show x
        , \m _ ->
            trading
              (following (leaning 0.7) (sandbox x m ordinary Overthrowable))
        )
      | x <- [minBound .. maxBound]
      ]
        <> [(show x, assign x) | x <- [minBound .. maxBound]]
    setupFor world mandate seed =
      Setup
        ( learning
            (welcoming (debating (gossipy (organising (world mandate seed)))))
        )
        seed
        Endless
        Surveyed
    figures =
      [ ("inflation", (.flow.inflation))
      , ("unemployment", unemployment)
      , ("debt", publicDebtRatio)
      , ("trust", (.flow.trust))
      , ("expected", (.state.expectedInflation))
      , ("capital", \x -> x.state.capital / x.state.labourForce / x.state.productivity)
      ]
        :: [(String, Snapshot -> Double)]
    -- Five years in office. 'Nothing' if it ended before.
    reign chosen = either (const Nothing) go (begin chosen)
      where
        go g = case phase g of
          Over _ -> Nothing
          InMeeting _ ->
            let now = present g
             in go
                  (decide (ruleOfThumb (calibrationOf g) now.time (Just now)) g)
          _ | elapsed g >= 5 * stepsPerYear -> Just g
          _ -> go (advance g)
    present = NonEmpty.head . Game.snapshots
    -- Without any chance, and under the inputs of the first one.
    ahead g x = iterate next x !! stepsPerYear
      where
        q = (setup g).scenario.params
        cal = calibrationOf g
        inputs = undisturbed (inForce g).policy (present g).inputs.fiscal
        next y = case snd (carryOn Unshakeable q cal inputs (founded 0 y.state)) of
          Alive _ _ s _ -> snapshotAt q cal 0 False inputs s
          Dead _ z -> z
    calibrationOf g =
      either (error . show) id (calibrate (setup g).scenario.params)
    factsOf g =
      Facts
        { course = courseOf g
        , published =
            case history g of
              latest NonEmpty.:| earlier ->
                latest
                  NonEmpty.:| [ x
                              | x <- earlier
                              , ( round (x.time * fromIntegral stepsPerYear)
                                    :: Int
                                )
                                  `mod` 4
                                  == 0
                              ]
        , past = []
        }
    median xs = case sort xs of
      [] -> 0
      ys -> ys !! (length ys `div` 2)

council :: [String] -> IO ()
council names =
  sequence_
    [ printf
        "%-20s %-8s %-5s lost %2d of %d; two terms %3.0f%%; favour %5.2f; independence %.2f (%3.0f%% below 0.8); demands %.1f, met %3.0f%%; spread %3.0f%%\n"
        name
        habit
        (if organised then "waves" else "none")
        (length [() | (_, _, True) <- ends])
        (length ends)
        (100 * mean [chance | (chance, _, _) <- ends])
        (mean [r.favour | (_, r, _) <- ends])
        (mean [r.independence | (_, r, _) <- ends])
        (100 * mean [if doubted g then 1 else 0 | g <- games])
        (mean [fromIntegral (length (asked g)) | g <- games])
        ( 100
            * fromIntegral (length (concatMap met games))
            / max 1 (fromIntegral (length (concatMap judged games)))
            :: Double
        )
        (100 * mean [if spread g then 1 else 0 | g <- games])
    | (name, world) <- worlds
    , null names || name `elem` names
    , (habit, pressed, answer) <-
        [ ("alone", id, \_ _ a -> a)
        , ("refuse", bargaining, \_ _ a -> a)
        , ("comply", bargaining, heeding (\_ _ -> True))
        , ("choosy", bargaining, heeding reasonable)
        , ("wrongly", bargaining, heeding mistaken)
        , ("textbook", bargaining, \g _ -> rated (guide g))
        , ("flatter", bargaining, \g now -> heeding (\_ _ -> True) g now . flattering g)
        ]
    , organised <- [False, True]
    , let games =
            [ govern
                answer
                ( start
                    ( Setup
                        ( (if organised then organising else id)
                            (rules (pressed (world (Seed n))))
                        )
                        (Seed n)
                        Endless
                        Surveyed
                    )
                )
            | n <- [1 .. 40]
            ]
          ends = map summary games
    ]
  where
    worlds =
      [ ( show country
        , const
            ( trading
                ( sandbox
                    country
                    CentralBankWithInfluence
                    ordinary
                    Overthrowable
                )
            )
        )
      | country <- [minBound .. maxBound]
      ]
        <> [ (show what, assign what CentralBankWithInfluence)
           | what <- [minBound .. maxBound]
           ]
    start = either (error . show) id . begin
    rules = gossipy . debating . welcoming
    -- The course of ten years, oldest first.
    govern answer = unfoldr (fmap (\g -> (g, later g))) . Just
      where
        later g
          | (latestReport g).time >= 10 - 1e-6 = Nothing
          | Over _ <- phase g = Nothing
          | otherwise = Just (turn answer g)
    turn answer g = case phase g of
      InMeeting _ -> decide (choice answer g) g
      _ -> advance g
    choice answer g =
      let now = truth g
       in answer g now (ruleOfThumb (calibrationOf g) now.time (Just now))
    with policy a = Action{policy, wishes = a.wishes, appeal = a.appeal}
    rated rate a = with (setTo (max (-0.02) (min 0.2 rate)) a.policy) a
      where
        setTo policyRate PolicyInput{policyRate = _, ..} = PolicyInput{..}
    heeding heeds g now a = case relations g >>= (.demand) of
      Just d | heeds now d -> with (obeying d a.policy) a
      _ -> a
    guide g =
      let x = latestReport g in bookRate x.inflation x.unemployment
    -- Does what the government wants before it asks.
    flattering g = case rulers g of
      Just party ->
        rated
          (wishOf party (electionWithinYear (latestReport g).time) (guide g))
      Nothing -> id
    spread games =
      or [momentumOf (truth g).inputs.disturbance > 0.2 | g <- games]
    truth g = NonEmpty.head (Game.snapshots g)
    doubted games =
      or [r.independence < 0.8 | g <- games, Just r <- [relations g]]
    calibrationOf g =
      either (error . show) id (calibrate (setup g).scenario.params)
    -- Whether it does little harm.
    reasonable :: Snapshot -> Demand -> Bool
    reasonable now d = case d.claim of
      LowerRate -> d.level >= book now - 0.01
      HigherRate -> d.level <= book now + 0.01
      LooserBanks -> False
      _ -> True
    -- Obeys only where it does harm.
    mistaken now d =
      d.claim `elem` [LowerRate, HigherRate] && not (reasonable now d)
    book now = bookRate now.flow.inflation (unemployment now)
    summary games =
      ( if fallen
          then 0
          else
            product
              [ renewalChance (rapport g) (latestReport g)
              | t <- [5, 10]
              , g : _ <- [[g | g <- games, (latestReport g).time >= t - 1e-6]]
              ]
      , fromMaybe strangers (relations final)
      , fallen
      )
      where
        final = last games
        fallen = case phase final of
          Over _ -> True
          _ -> False
    turns games = [t | News{event = Negotiated t} <- news (last games)]
    asked games = [() | Demanded _ <- turns games]
    met games = [() | Complied _ <- turns games]
    judged games = met games <> [() | Defied _ <- turns games]
    mean xs = sum xs / fromIntegral (length xs) :: Double

-- | How often the governor of each assignment is overthrown within a first term and
-- within ten years, by strategy.
assignments :: [String] -> IO ()
assignments names =
  sequence_
    [ printf
        "%-16s %-24s %-12s lost in 5 years %3d, in 10 years %3d of %d; emergencies %3d\n"
        (show what)
        (show mandate)
        name
        (length [() | (_, Just t) <- runs, t <= 5])
        (length [() | (_, Just _) <- runs])
        (length runs)
        (length [() | (True, _) <- runs])
    | what <- [minBound .. maxBound]
    , null names || show what `elem` names
    , mandate <- [CentralBankOnly]
    , let worlds =
            [ (Seed n, learning (assign what mandate (Seed n)))
            | n <- [1 .. 100]
            ]
    , (name, strategy) <-
        [ ("predecessor", predecessor)
        , ("neutral", const steady)
        , ("rule", const ruleOfThumb)
        , ("tough", const tough)
        , ("firefighter", const firefighter)
        , ("defender", const defender)
        ]
    , let runs = [play' world seed (strategy world) | (seed, world) <- worlds]
    ]
  where
    play' world seed strategy =
      case play
        world
        seed
        (succeeding world strategy)
        (10 + fromIntegral world.priorYears) of
        Left problem -> error (show problem)
        Right outcomes ->
          ( or [unrest x >= 0.6 | Running x <- outcomes]
          , case [x.time | Collapsed _ x <- outcomes] of
              t : _ -> Just t
              [] -> Nothing
          )
    -- The rule of thumb, but no interest at all while banks or jobs are in distress.
    firefighter cal now seen =
      let action = ruleOfThumb cal now seen
          distress x = x.flow.creditSupply < 0.9 || unemployment x > 0.12
       in if maybe False distress seen
            then
              Action
                { policy = action.policy{policyRate = 0}
                , wishes = action.wishes
                , appeal = silent
                }
            else action
    -- As tough, and buy back the foreign reserves until they are ample.
    defender cal now seen =
      let action = tough cal now seen
          scarce x = x.state.foreignReserves < 0.15 * x.flow.nominalOutput
       in Action
            { policy =
                action.policy
                  { policyRate = action.policy.policyRate
                  , intervention = if maybe False scarce seen then 0.03 else 0
                  }
            , wishes = action.wishes
            , appeal = silent
            }
    -- Fight current inflation only, whatever happens to jobs and banks.
    tough cal now seen =
      let action = steady cal now seen
          rate x =
            max
              0
              ( min
                  0.15
                  (neutralRate + 2 * (x.flow.inflation - inflationTarget))
              )
       in Action
            { policy =
                action.policy
                  { policyRate = maybe neutralRate rate seen
                  , bondShareTarget = normalBondShare
                  }
            , wishes = action.wishes
            , appeal = silent
            }

situations :: IO ()
situations = do
  report "baseline" conventional steady 100 [100]
  let hike = rateSchedule (\t -> if t < 1 then 0.03 else 0.05)
  report "hike, conventional" conventional hike 30 [3, 5, 10, 20]
  report "hike, concentrated wealth" concentratedWealth hike 30 [3, 5, 10, 20]
  report "hike, shared wealth" sharedWealth hike 30 [3, 5, 10, 20]
  mapM_
    ( \r ->
        report
          (printf "fragile, rate to %.0f%%" (100 * r))
          fragile
          (rateSchedule (\t -> if t < 3 then 0.03 else r))
          20
          [5, 10]
    )
    [0.03, 0.05, 0.06, 0.07]
  mapM_
    ( \r ->
        report
          (printf "supply crunch, rate to %.0f%%" (100 * r))
          supplyCrunch
          (rateSchedule (\t -> if t >= 1.5 && t < 4 then r else 0.03))
          20
          [2, 3, 5, 10]
    )
    [0.03, 0.07]
  mapM_
    ( \r ->
        report
          (printf "austerity, rate to %.0f%%" (100 * r))
          austere
          (rateSchedule (\t -> if t < 1 then 0.03 else r))
          100
          [5, 10, 15, 20]
    )
    [0.03, 0]
  mapM_
    ( \share ->
        report
          (printf "bond share %.0f%%, hike at 6" (100 * share))
          conventional
          (easing share)
          15
          [5.95, 6]
    )
    [0.25, 0.55]
  where
    easing share cal now _ =
      Action
        { policy =
            neutralPolicy
              { policyRate = if now < 6 then 0.03 else 0.05
              , bondShareTarget = if now < 1 then normalBondShare else share
              }
        , wishes = neutralFiscal cal
        , appeal = silent
        }

-- | What each incident does to an ordinary economy when nobody reacts.
incidents :: IO ()
incidents = do
  putStrLn "without trade"
  mapM_ (line conventional) (filter (not . fromAbroad) [minBound .. maxBound])
  putStrLn "with trade"
  mapM_ (line (trading conventional)) [minBound .. maxBound]
  where
    line country kind =
      printf
        "%-16s gap %5.2f to %4.2f  inflation %4.2f to %4.2f\n"
        (show kind)
        (minimum (gaps country kind))
        (maximum (gaps country kind))
        (minimum (rates country kind))
        (maximum (rates country kind))
    gaps country = map ((100 *) . outputGap) . after country
    rates country = map ((100 *) . (.flow.inflation)) . after country
    after country kind =
      ( run
          country{incidents = [Incident{kind, begins = 1, severity = 1}]}
          steady
          4
      ).snapshots

-- | How much each instrument moves the statistics of an ordinary economy, compared
-- with leaving it alone.
levers :: IO ()
levers = do
  mapM_
    (uncurry (lever conventional))
    [ ("policy rate +1", \x -> Action{policy = x.policy{policyRate = 0.04}, wishes = x.wishes, appeal = silent})
    , ("bond share +20", \x -> Action{policy = x.policy{bondShareTarget = 0.45}, wishes = x.wishes, appeal = silent})
    , ("interest on reserves -50", \x -> Action{policy = x.policy{reserveRemuneration = 0.5}, wishes = x.wishes, appeal = silent})
    , ("capital requirement +2", \x -> Action{policy = x.policy{capitalRequirement = 0.12}, wishes = x.wishes, appeal = silent})
    , ("spending +1", \x -> x{wishes = x.wishes{spendingShare = x.wishes.spendingShare + 0.01}})
    , ("tax rate +1", \x -> x{wishes = x.wishes{taxRate = x.wishes.taxRate + 0.01}})
    , ("worker relief +1", \x -> x{wishes = x.wishes{workerRelief = 0.01}})
    , ("owner relief +1", \x -> x{wishes = x.wishes{ownerRelief = 0.01}})
    , ("job guarantee +50", \x -> x{wishes = x.wishes{jobGuarantee = 0.5}})
    ]
  mapM_
    (uncurry (lever (trading conventional)))
    [ ("policy rate +1, with trade", \x -> Action{policy = x.policy{policyRate = 0.04}, wishes = x.wishes, appeal = silent})
    , ("intervention +1, with trade", \x -> Action{policy = buying 0.01 x, wishes = x.wishes, appeal = silent})
    , ("intervention -1, with trade", \x -> Action{policy = buying (-0.01) x, wishes = x.wishes, appeal = silent})
    ]
  where
    buying :: Double -> Action -> PolicyInput
    buying amount x =
      x.policy{policyRate = x.policy.policyRate, intervention = amount}
    lever :: Scenario -> String -> (Action -> Action) -> IO ()
    lever country name change = do
      printf "%s\n" name
      let xs =
            (run country (\cal t seen -> change (steady cal t seen)) 10).snapshots
          base = (run country steady 10).snapshots
      mapM_
        ( \t ->
            mapM_ (row t) (find ((>= t - 1e-9) . (.time) . fst) (zip xs base))
        )
        [0, 0.25, 0.5, 1, 2, 5, 10]
    row :: Double -> (Snapshot, Snapshot) -> IO ()
    row t (x, y) =
      printf
        "   t%5.2f  jobless %+5.2f  inflation %+5.2f  long %+5.2f  loan %+5.2f  interest %+5.2f  deficit %+5.2f  public debt %+6.2f  firm debt %+6.2f  capital %+5.2f  currency %+6.2f  current account %+5.2f  reserves %+6.2f\n"
        t
        (d unemployment)
        (d (.flow.inflation))
        (d (.flow.longRate))
        (d (.flow.loanRate))
        (d (\z -> z.flow.publicInterest / z.flow.nominalOutput))
        (d (\z -> z.flow.deficit / z.flow.nominalOutput))
        (d publicDebtRatio)
        (d firmDebtRatio)
        (d capitalAdequacy)
        (d (.state.exchangeRate))
        (d (\z -> z.flow.currentAccount / z.flow.nominalOutput))
        (d (\z -> z.state.foreignReserves / z.flow.nominalOutput))
      where
        d :: (Snapshot -> Double) -> Double
        d f = 100 * (f x - f y)

-- | What the platform of each party does to an ordinary economy when the central bank
-- does not react, compared with a government that changes nothing.
parties :: IO ()
parties = mapM_ party [minBound .. maxBound]
  where
    party who = do
      printf "%s\n" (show who)
      let rule = platformOf who
          -- The player plays the government here.
          scenario = conventional{authority = ConsolidatedGovernment}
          xs = (run scenario (governed rule) 10).snapshots
          base = (run conventional steady 10).snapshots
      mapM_
        ( \t ->
            mapM_ (row t) (find ((>= t - 1e-9) . (.time) . fst) (zip xs base))
        )
        [0.5, 1, 2, 5, 10]
    governed rule cal t seen =
      let calmly = steady cal t seen
          wishes = calmly.wishes :: FiscalInput
          goal = fromMaybe normalSpendingShare rule.temperament.spendingGoal
       in Action
            { policy = calmly.policy
            , wishes =
                wishes
                  { spendingShare =
                      goal + (normalSpendingShare - goal) * exp (-(t / 2))
                  , taxRate = wishes.taxRate + rule.taxShift
                  , investmentSupport = rule.investmentPolicy
                  }
            , appeal = silent
            }
    row :: Double -> (Snapshot, Snapshot) -> IO ()
    row t (x, y) =
      printf
        "   t%5.2f  jobless %+5.2f  inflation %+5.2f  deficit %+5.2f  public debt %+6.2f  firm debt %+6.2f  spending %5.2f\n"
        t
        (d unemployment)
        (d (.flow.inflation))
        (d (\z -> z.flow.deficit / z.flow.nominalOutput))
        (d publicDebtRatio)
        (d firmDebtRatio)
        (100 * x.inputs.fiscal.spendingShare)
      where
        d :: (Snapshot -> Double) -> Double
        d f = 100 * (f x - f y)

-- | Numbers in [0, 1), reproducible from an index.
uniforms :: Int -> [Double]
uniforms = unfoldr (Just . nextDouble) . mkSMGen . fromIntegral

between :: Double -> Double -> Double -> Double
between lo hi u = lo + (hi - lo) * u

-- | Sensible governance should win far more often than erratic governance.
governance :: IO ()
governance = do
  tally
    "rule-based"
    [ runFrom (Seed (fromIntegral i)) (country i) ruleOfThumb 30
    | i <- [1 .. 150]
    ]
  tally
    "erratic"
    [ runFrom (Seed (fromIntegral i)) (country i) (erratic i) 30
    | i <- [1 .. 150]
    ]
  tally
    "rule-based, with trade"
    [ runFrom (Seed (fromIntegral i)) (trading (country i)) ruleOfThumb 30
    | i <- [1 .. 150]
    ]
  where
    country i =
      baselineScenario
        { shocks =
            [ SupplyShock
                { begins = 8
                , ends = 10
                , capacityLoss = 0.06
                , costPush = 0.03
                }
            ]
        , params = case uniforms i of
            a : b : c : d : e : f : g : h : j : k : l : _ ->
              baseline
                { confidenceProfitWeight = between 0.3 1.2 a
                , confidenceUtilisationWeight = between 0.3 1.2 b
                , investmentConfidenceSensitivity = between 0.005 0.025 c
                , speculation = between 0.02 0.1 d
                , initialFirmDebt = between 0.4 1.8 e
                , initialPublicDebt = between 0.3 2 f
                , defaultSensitivity = between 10 22 g
                , investmentRateSensitivity = between 0.05 0.3 h
                , consumptionRateSensitivity = between 0 0.4 j
                , workerDepositShare = between 0.2 0.6 k
                , socialFragility = between 0.4 1.2 l
                }
            _ -> baseline
        }
    erratic i cal now _ =
      Action
        { policy = case drop (20 + 2 * floor (2 * now)) (uniforms i) of
            a : b : _ ->
              neutralPolicy
                { policyRate = between 0 0.12 a
                , bondShareTarget = between 0.05 0.9 b
                }
            _ -> neutralPolicy
        , wishes = neutralFiscal cal
        , appeal = silent
        }
    tally :: String -> [Run] -> IO ()
    tally name runs = do
      printf
        "%s governance: %d of %d collapse within 30 years; lowest debt %.0f%%; largest error %.0e\n"
        name
        (length [() | Run{ending = Just _} <- runs])
        (length runs)
        (100 * minimum (concatMap (map publicDebtRatio . (.snapshots)) runs))
        (maximum [abs (balanceSheetError x) | r <- runs, x <- r.snapshots])
      mapM_
        ( \why ->
            printf
              "   %s: %d\n"
              (show why)
              ( length
                  [() | Run{ending = Just (_, found)} <- runs, found == why]
              )
        )
        (map Overthrown [minBound ..] <> map BrokenDown [minBound ..])

-- | How often a fragile country survives, by the player's reaction to the first warning.
survival :: IO ()
survival = do
  printf
    "%d of %d countries reach the warning; %.0f%% survive if ignored\n"
    (length crises)
    candidates
    (share ignored)
  printf
    "from warning to collapse: mean %.2f years, min %.2f, max %.2f\n"
    (sum delays / fromIntegral (length delays))
    (minimum delays)
    (maximum delays)
  mapM_
    row
    [ ("cut to 1%, public money", const 0.01, 4)
    , ("cut to 1%", const 0.01, 0)
    , ("cut by 2 points", subtract 0.02, 0)
    , ("public money", id, 4)
    ]
  where
    candidates = 90 :: Int
    crises =
      [ (c, x.time)
      | i <- [1 .. candidates]
      , let c = crisis i
      , Just x <- [warning c]
      ]
    warning (scenario, hike, support) =
      find
        ((>= 0.3) . unrest)
        (run scenario (respond hike support Nothing) 11).snapshots
    ignored (scenario, hike, support) _ =
      run scenario (respond hike support Nothing) 11
    delays =
      [ t - warned
      | (c, warned) <- crises
      , Just (t, _) <- [(ignored c warned).ending]
      ]
    share attempt =
      100
        * fromIntegral
          ( length
              [ ()
              | (c, warned) <- crises
              , Nothing <- [(attempt c warned).ending]
              ]
          )
        / fromIntegral (length crises)
        :: Double
    row :: (String, Double -> Double, Double) -> IO ()
    row (name, cut, money) =
      printf
        "   %-26s %s\n"
        name
        ( unwords
            [ printf "%3.0f%%" (share (react cut money (late / 8)))
            | late <- [0, 1, 2, 4]
            ]
        )
    react cut money late (scenario, hike, support) warned =
      run scenario (respond hike support (Just (warned + late, cut, money))) 11
    crisis i = case uniforms (7919 * i) of
      a : b : c : d : e : f : g : h : j : k : _ ->
        ( fragile
            { params =
                fragile.params
                  { confidenceProfitWeight = between 0.8 1.2 a
                  , confidenceUtilisationWeight = between 0.8 1.2 b
                  , investmentConfidenceSensitivity = between 0.015 0.025 c
                  , speculation = between 0.05 0.1 d
                  , initialFirmDebt = between 1.3 1.9 e
                  , defaultSensitivity = between 16 22 f
                  , socialFragility = between 0.4 1.2 g
                  }
            , initialConfidence = between 0 0.4 h
            }
        , between 0.06 0.1 j
        , between 0 2 k
        )
      _ -> (fragile, 0.07, 1)
    respond hike support reaction cal now _ =
      Action
        { policy =
            neutralPolicy{policyRate = rate}
        , wishes = (neutralFiscal cal){bankSupport = support + extra}
        , appeal = silent
        }
      where
        before = if now < 3 then 0.03 else hike
        (rate, extra) = case reaction of
          Just (t0, cut, money)
            | now >= t0 -> (cut hike, if now >= t0 + 0.25 then money else 0)
          _ -> (before, 0)
