{- | Run a pure signal function one step at a time.

"Data.MonadicStreamFunction" can only consume a whole list of inputs at once, or
run in 'IO'. An interactive game learns its inputs one by one.
-}
module CentralBank.Stepping (step) where

import Data.Functor.Identity (Identity (..))
import Data.MonadicStreamFunction (MSF)
-- SAFETY: 'unMSF' is the documented definition of an MSF, namely one step that
-- yields an output and the continuation. Running it breaks no invariant, and
-- dunai offers no public, pure equivalent. Only this module may import it.
import Data.MonadicStreamFunction.InternalCore (unMSF)

-- | The output for one input, and the signal function for the inputs after it.
step :: MSF Identity a b -> a -> (b, MSF Identity a b)
step machine = runIdentity . unMSF machine
