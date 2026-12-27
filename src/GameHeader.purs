module GameHeader
  ( GameHeader
  , gameHeader
  ) where

import Prelude

import Clocks (Clocks)
import Countdown (countdown, idleCountdown)
import Data.DateTime.Instant (Instant)
import Data.DateTime.Instant as Instant
import Data.Foldable (foldMap)
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.Number.Format as NumberFormat
import Field (Field)
import Field as Field
import Halogen.HTML as HH
import Html (cls)
import Player (Player(..))
import PlayerDot (playerDot)
import Render (DrawSettings)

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
  -- | The current position.
  , field :: Field
  -- | The position on the board, which is an older one when viewing the history.
  , shownField :: Field
  -- | The move on the board, if it's not the latest one.
  , history :: Maybe { move :: Int, total :: Int }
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
      , playerDot drawSettings Red
      , name Red game.redName
      , HH.div [ cls "score" ]
          $ [ HH.text $ show (Field.scoreRed game.shownField) <> " : " <> show (Field.scoreBlack game.shownField) ]
              <> foldMap (\{ move, total } -> [ HH.span [ cls "history-move" ] [ HH.text $ show move <> " / " <> show total ] ]) game.history
      , name Black game.blackName
      , playerDot drawSettings Black
      , clock Black "black" game.timeLeft.black
      ]
