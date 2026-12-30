{- | What the instruments generally do to the statistics, for teaching.

The numbers are those of an ordinary country that trades, when nothing else happens: once if
people follow standard economics (@leaning 1@), and once if they behave as MMT says
(@leaning 0@). The tests compare them with the simulation.
-}
module CentralBank.Web.Influence
  ( Influence (..)
  , influences
  , unitOf
  , Direction (..)
  , direction
  )
where

import CentralBank.Web.Dial
import CentralBank.Web.Statistic

data Influence = Influence
  { on :: !Statistic
  , after :: !Double
    -- ^ In years.
  , standard, mmt :: !Double
    -- ^ In percentage points, when the dial is moved by 'unitOf' for good.
  }
  deriving (Show, Eq)

-- | In the units of 'reading'. Negative for dials that are usually at the top.
unitOf :: Dial -> Double
unitOf = \case
  BondHoldings -> 10
  ReserveInterest -> -50
  CapitalRule -> 2
  PublicJobs -> 50
  _ -> 1

data Direction = Up | Down | EitherWay
  deriving (Show, Eq)

-- | Where the statistic goes when the dial is moved from one value to another.
direction :: Dial -> Double -> Double -> Influence -> Direction
direction dial before after i
  | i.standard * i.mmt < 0 = EitherWay
  | (i.standard + i.mmt > 0) == ((after > before) == (unitOf dial > 0)) = Up
  | otherwise = Down

{- | In the order in which they become visible. Support for the banks and emergency
loans have none in normal times, because they only fill gaps.
-}
influences :: Dial -> [Influence]
influences = \case
  PolicyRate ->
    [ Influence LoanRate 1 0.6 0.8
    , Influence ExchangeRate 1 (-1.8) (-1.8)
    , Influence Unemployment 2 2.9 2
    , Influence Inflation 5 (-1.3) (-0.8)
    , Influence PublicInterest 5 1 1.1
    , Influence FirmDebt 5 2.6 (-2.1)
    ]
  BondHoldings ->
    [ Influence LongRate 2 (-0.24) (-0.26)
    , Influence LoanRate 2 (-0.12) (-0.13)
    , Influence Unemployment 2 (-0.24) (-0.17)
    , Influence Inflation 5 0.2 0.09
    , Influence PublicInterest 5 (-0.17) (-0.16)
    ]
  ForeignExchange ->
    [ Influence ExchangeRate 1 1.8 1.8
    , Influence CurrentAccount 2 0.1 0.14
    , Influence Unemployment 2 (-0.8) (-0.5)
    , Influence Inflation 2 0.4 0.3
    , Influence ForeignReserves 5 5.1 5.2
    ]
  EmergencyLoans -> []
  ReserveInterest ->
    [ Influence PublicInterest 0 (-0.5) (-0.5)
    , Influence Unemployment 2 (-0.3) 0.4
    , Influence Inflation 5 0.2 (-0.2)
    ]
  CapitalRule ->
    [ Influence LoanRate 0 0.3 0.3
    , Influence Unemployment 2 1.5 0.9
    , Influence CapitalAdequacy 5 2 2
    , Influence Inflation 5 (-0.7) (-0.3)
    ]
  Spending ->
    [ Influence Unemployment 1 (-0.9) (-1.5)
    , Influence Inflation 2 0.4 0.8
    , Influence Deficit 0 0.6 0.6
    ]
  Tax ->
    [ Influence Deficit 0.25 (-0.9) (-0.8)
    , Influence Unemployment 2 0 1.3
    , Influence Inflation 5 (-0.1) (-0.6)
    ]
  WorkerPayments ->
    [ Influence Deficit 0.25 1 0.8
    , Influence Unemployment 2 (-0.3) (-1.6)
    , Influence Inflation 2 0.1 0.6
    ]
  OwnerPayments ->
    [ Influence Deficit 0.25 1.1 0.9
    , Influence Unemployment 2 0.7 (-0.9)
    , Influence Inflation 2 (-0.2) 0.3
    ]
  PublicJobs ->
    [ Influence Unemployment 0 (-1.5) (-1.5)
    , Influence Deficit 0 0.16 0.16
    , Influence Inflation 5 0.26 0.34
    ]
  BankSupport -> []
