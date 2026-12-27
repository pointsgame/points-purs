module PlayerDot
  ( playerDot
  ) where

import Prelude

import Halogen.HTML as HH
import Halogen.Svg.Attributes as SA
import Halogen.Svg.Elements as SE
import Player (Player)
import Render (DrawSettings, playerColor)

-- | A dot of the player's color.
playerDot :: forall w i. DrawSettings -> Player -> HH.HTML w i
playerDot drawSettings player = SE.svg
  [ SA.classes [ HH.ClassName "player-dot" ], SA.viewBox 0.0 0.0 10.0 10.0 ]
  [ SE.circle [ SA.cx 5.0, SA.cy 5.0, SA.r 4.0, SA.fill $ SA.Named $ playerColor drawSettings player ] ]
