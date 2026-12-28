-- | Light or dark colours, which static/theme.js applies to the page and remembers.
module CentralBank.Web.Theme (Theme (..), themeKey, themeFrom) where

import Data.List (find)
import Data.Maybe (fromMaybe)
import Miso.String (MisoString)

data Theme
  = -- | As the device is set.
    Automatic
  | Light
  | Dark
  deriving (Show, Eq, Ord, Enum, Bounded)

-- | What static/theme.js calls it.
themeKey :: Theme -> MisoString
themeKey = \case
  Automatic -> "auto"
  Light -> "light"
  Dark -> "dark"

-- | Whatever is unknown leaves the choice to the device, as static/theme.js does.
themeFrom :: MisoString -> Theme
themeFrom key =
  fromMaybe Automatic (find ((== key) . themeKey) [minBound .. maxBound])
