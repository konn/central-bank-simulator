{- | What the instruments generally do to the statistics, for teaching.

The numbers are those of an ordinary country in which nothing else happens. The
tests compare them with the simulation.
-}
module CentralBank.Web.Influence
  ( Influence (..)
  , influences
  , unitOf
  , goesUp
  )
where

import CentralBank.Web.Dial
import CentralBank.Web.Statistic

data Influence = Influence
  { on :: !Statistic
  , after :: !Double
    -- ^ In years.
  , change :: !Double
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

-- | Whether the statistic rises when the dial is moved from one value to another.
goesUp :: Dial -> Double -> Double -> Influence -> Bool
goesUp dial before after i =
  (i.change > 0) == ((after > before) == (unitOf dial > 0))

{- | In the order in which they become visible. Support for the banks and emergency
loans have none in normal times, because they only fill gaps.
-}
influences :: Dial -> [Influence]
influences = \case
  PolicyRate ->
    [ Influence LoanRate 1 0.8
    , Influence Unemployment 2 2.1
    , Influence Inflation 5 (-0.75)
    , Influence PublicInterest 5 0.9
    , Influence FirmDebt 5 (-2.4)
    ]
  BondHoldings ->
    [ Influence LongRate 2 (-0.26)
    , Influence LoanRate 2 (-0.13)
    , Influence Unemployment 2 (-0.23)
    , Influence Inflation 5 0.14
    , Influence PublicInterest 5 (-0.15)
    ]
  EmergencyLoans -> []
  ReserveInterest ->
    [ Influence PublicInterest 0 (-0.3)
    , Influence Unemployment 2 0.31
    , Influence Inflation 5 (-0.17)
    ]
  CapitalRule ->
    [ Influence LoanRate 0 0.3
    , Influence Unemployment 2 1.3
    , Influence CapitalAdequacy 5 2
    , Influence Inflation 5 (-0.47)
    ]
  Spending ->
    [ Influence Unemployment 1 (-2)
    , Influence Inflation 2 1.2
    , Influence Deficit 0 0.5
    ]
  Tax ->
    [ Influence Deficit 0.25 (-0.7)
    , Influence Unemployment 2 1.8
    , Influence Inflation 5 (-0.8)
    ]
  WorkerPayments ->
    [ Influence Deficit 0.25 0.8
    , Influence Unemployment 2 (-2.2)
    , Influence Inflation 2 0.9
    ]
  OwnerPayments ->
    [ Influence Deficit 0.25 0.9
    , Influence Unemployment 2 (-1.3)
    , Influence Inflation 2 0.4
    ]
  PublicJobs ->
    [ Influence Unemployment 0 (-1.5)
    , Influence Deficit 0 0.16
    , Influence Inflation 5 0.38
    ]
  BankSupport -> []
