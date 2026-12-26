-- | Scales with round numbers.
module CentralBank.Web.View.Axis (gridLines) where

{- | Between two and seven evenly spaced round numbers that enclose the interval.
The interval must be finite and must not be empty.
-}
gridLines :: Double -> Double -> [Double]
gridLines lo hi = [fromIntegral n * unit | n <- [first .. final]]
  where
    first = floor (lo / unit + 1e-9) :: Int
    final = max (first + 1) (ceiling (hi / unit - 1e-9))
    rough = (hi - lo) / 4
    magnitude = 10 ^^ (floor (logBase 10 rough) :: Int)
    unit =
      magnitude
        * case rough / magnitude of
          x
            | x <= 1 -> 1
            | x <= 2 -> 2
            | x <= 5 -> 5
            | otherwise -> 10
