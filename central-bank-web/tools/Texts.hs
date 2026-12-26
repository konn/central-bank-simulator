-- | Checks the YAML file with the texts of the game and writes it as JSON.
module Main (main) where

import Data.Aeson (Value, encode)
import Data.ByteString.Lazy qualified as Lazy
import Data.Yaml (decodeFileWithWarnings, prettyPrintParseException)
import Miso.String (fromMisoString, ms)
import System.Environment (getArgs)
import System.Exit (die)

import CentralBank.Web.Texts (readTexts)

main :: IO ()
main =
  getArgs >>= \case
    [from, to] -> do
      parsed <- decodeFileWithWarnings from
      json <- case parsed of
        Left problem -> die (from <> ": " <> prettyPrintParseException problem)
        Right (repeated@(_ : _), _) -> die (from <> ": " <> show repeated)
        Right ([], value) -> pure (encode (value :: Value))
      case readTexts (ms json) of
        Left problem -> die (from <> ": " <> fromMisoString problem)
        Right _ -> Lazy.writeFile to json
    _ -> die "usage: central-bank-texts FROM.yaml TO.json"
