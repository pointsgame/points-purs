-- | Colors of the field. `DrawSettings` holds the ones for the light theme, and
-- | these replace them in the dark one.
module BoardColors
  ( BoardColors
  , defaultDarkColors
  , fromDrawSettings
  , withColors
  ) where

import Render (DrawSettings)

type BoardColors = { gridColor :: String, redColor :: String, blackColor :: String }

-- | Black color wouldn't be visible on a dark field, so it is replaced with white.
defaultDarkColors :: BoardColors
defaultDarkColors = { gridColor: "#6f7782", redColor: "#f2f2f2", blackColor: "#ff4747" }

fromDrawSettings :: DrawSettings -> BoardColors
fromDrawSettings { gridColor, redColor, blackColor } = { gridColor, redColor, blackColor }

withColors :: BoardColors -> DrawSettings -> DrawSettings
withColors { gridColor, redColor, blackColor } = _ { gridColor = gridColor, redColor = redColor, blackColor = blackColor }
