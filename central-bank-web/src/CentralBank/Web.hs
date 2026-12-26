-- | Entry point of the browser game.
module CentralBank.Web (startGame) where

import Miso (defaultEvents, startApp)
import Miso.DSL (fromJSValUnchecked, jsg)
import Miso.Event.Types (pointerEvents)
import Miso.String (fromMisoString)

import CentralBank.Web.App (app)
import CentralBank.Web.Texts (readTexts)

-- | The page has to put the texts, as JSON, into a global variable beforehand.
startGame :: IO ()
startGame = do
  json <- fromJSValUnchecked =<< jsg "centralBankTexts"
  case readTexts json of
    Left problem -> fail ("texts.json: " <> fromMisoString problem)
    Right texts -> startApp (defaultEvents <> pointerEvents) (app texts)
