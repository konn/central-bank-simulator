{- | Reproduces the experiments of docs/DESIGN.md §6.

Usage: @central-bank-simulator [situations|survival|governance]@. Without an
argument, everything is printed.
-}
module Main (main) where

import Data.List (find, unfoldr)
import System.Environment (getArgs)
import System.Random.SplitMix (mkSMGen, nextDouble)
import Text.Printf (printf)

import CentralBank.Disturbance (SupplyShock (..))
import CentralBank.Economy
import CentralBank.Economy.Dynamics
import CentralBank.Economy.Params
import CentralBank.Economy.State (State (..))
import CentralBank.Random (Seed (..))
import CentralBank.Scenarios
import CentralBank.Simulation

main :: IO ()
main =
  getArgs >>= \case
    [] -> situations >> governance >> survival
    ["situations"] -> situations
    ["governance"] -> governance
    ["survival"] -> survival
    _ ->
      putStrLn "usage: central-bank-simulator [situations|governance|survival]"

-- | A run, reduced to its snapshots and how it ended.
data Run = Run{snapshots :: [Snapshot], ending :: Maybe (Double, Collapse)}

run :: Scenario -> Strategy -> Double -> Run
run scenario strategy years =
  case play scenario (Seed 42) strategy years of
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
            PolicyInput
              { policyRate = if now < 6 then 0.03 else 0.05
              , bondShareTarget = if now < 1 then normalBondShare else share
              }
        , wishes = neutralFiscal cal
        }

-- | Numbers in [0, 1), reproducible from an index.
uniforms :: Int -> [Double]
uniforms = unfoldr (Just . nextDouble) . mkSMGen . fromIntegral

between :: Double -> Double -> Double -> Double
between lo hi u = lo + (hi - lo) * u

-- | Ordinary governance must never end in defeat; erratic governance often should.
governance :: IO ()
governance = do
  tally "rule-based" [run (country i) ruleOfThumb 30 | i <- [1 .. 150]]
  tally "erratic" [run (country i) (erratic i) 30 | i <- [1 .. 150]]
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
              PolicyInput
                { policyRate = between 0 0.12 a
                , bondShareTarget = between 0.05 0.9 b
                }
            _ -> neutralPolicy
        , wishes = neutralFiscal cal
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
            PolicyInput{policyRate = rate, bondShareTarget = normalBondShare}
        , wishes = (neutralFiscal cal){bankSupport = support + extra}
        }
      where
        before = if now < 3 then 0.03 else hike
        (rate, extra) = case reaction of
          Just (t0, cut, money)
            | now >= t0 -> (cut hike, if now >= t0 + 0.25 then money else 0)
          _ -> (before, 0)
