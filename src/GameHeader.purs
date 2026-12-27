module GameHeader
  ( GameHeader
  , gameHeader
  ) where

import Prelude

import Clocks (Clocks)
import Countdown (countdown, idleCountdown)
import Data.DateTime.Instant (Instant)
import Data.DateTime.Instant as Instant
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.Number.Format as NumberFormat
import Field (Field)
import Field as Field
import Halogen.HTML as HH
import Halogen.Svg.Attributes as SA
import Halogen.Svg.Elements as SE
import Html (cls)
import Player (Player(..))
import Render (DrawSettings, playerColor)

type GameHeader =
  { gameId :: String
  , redName :: String
  , blackName :: String
  , puttingTime :: Instant
  , timeLeft :: Clocks
  , finished :: Boolean
  , winner :: Maybe Player
  -- | The AI is choosing a move now.
  , thinking :: Boolean
  , field :: Field
  }

-- | The clocks, the names and the score of a game.
gameHeader :: DrawSettings -> GameHeader -> HH.PlainHTML
gameHeader drawSettings game =
  let
    -- A running animation keeps its start time when its parameters change, so
    -- each time the clocks are set they need a new name to start over.
    clockName = game.gameId <> "-" <> NumberFormat.toString (unwrap $ Instant.unInstant game.puttingTime)
    clock player color time =
      let
        clockId = clockName <> "-" <> color
        active = not game.finished && player == Field.nextPlayer game.field
      in
        HH.div [ cls "clock" ] [ if active then countdown clockId game.timeLeft.delay time else idleCountdown time ]
    dot player = SE.svg
      [ SA.classes [ HH.ClassName "player-dot" ], SA.viewBox 0.0 0.0 10.0 10.0 ]
      [ SE.circle [ SA.cx 5.0, SA.cy 5.0, SA.r 4.0, SA.fill $ SA.Named $ playerColor drawSettings player ] ]
    name player text =
      let
        element = case game.winner of
          Just winner | winner == player -> HH.strong
          Nothing | not game.finished -> HH.span
          _ -> HH.em
        isThinking = game.thinking && player == Field.nextPlayer game.field
      in
        element [ cls $ "player-name" <> if isThinking then " is-thinking" else "" ] [ HH.text text ]
  in
    HH.div
      [ cls "game-header" ]
      [ clock Red "red" game.timeLeft.red
      , dot Red
      , name Red game.redName
      , HH.div [ cls "score" ] [ HH.text $ show (Field.scoreRed game.field) <> " : " <> show (Field.scoreBlack game.field) ]
      , name Black game.blackName
      , dot Black
      , clock Black "black" game.timeLeft.black
      ]
