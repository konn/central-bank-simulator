{- | What the instruments generally do to the statistics, for teaching.

The numbers are those of an ordinary country in which nothing else happens. The
tests compare them with the simulation.
-}
module CentralBank.Web.Influence
  ( Influence (..)
  , influences
  , unitOf
  )
where

import CentralBank.Web.Dial
import CentralBank.Web.Statistic

data Influence = Influence
  { on :: !Statistic
  , after :: !Double
    -- ^ In years.
  , change :: !Double
    -- ^ In percentage points, when the dial is raised by 'unitOf' for good.
  }
  deriving (Show, Eq)

-- | In the units of 'reading'.
unitOf :: Dial -> Double
unitOf = \case
  BondHoldings -> 10
  _ -> 1

{- | In the order in which they become visible. Support for the banks has none in
normal times, because it only fills gaps in their capital.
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
  BankSupport -> []
