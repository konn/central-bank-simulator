-- | Entry point of the browser game.
module CentralBank.Web (startGame) where

import Miso (defaultEvents, startApp)
import Miso.Event.Types (pointerEvents)

import CentralBank.Web.App (app)

startGame :: IO ()
startGame = startApp (defaultEvents <> pointerEvents) app
