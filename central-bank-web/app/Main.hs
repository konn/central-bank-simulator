module Main (main) where

import CentralBank.Web (startGame)

-- SAFETY: The reactor entry point. static/boot.mjs calls it once, after the
-- WASI and JSFFI initialisation. On native GHC the plugin enabled in the
-- cabal file removes the declaration.
foreign export javascript "hs_start" main :: IO ()

main :: IO ()
main = startGame
