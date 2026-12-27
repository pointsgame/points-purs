-- | A game played on the server, as seen by a player or a spectator.
module OnlineGame
  ( OnlineGame
  , canPlay
  , fromServer
  , playerColor
  , putPoint
  , winner
  ) where

import Prelude

import Clocks (Clocks)
import Clocks as Clocks
import Data.Array as Array
import Data.DateTime.Instant (Instant)
import Data.List.NonEmpty (NonEmptyList)
import Data.List.NonEmpty as NonEmptyList
import Data.Maybe (Maybe(..))
import Data.Maybe as Maybe
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Field (Field, Pos)
import Field as Field
import Message as Message
import Player (Player(..))

type OnlineGame =
  { gameId :: Message.GameId
  , config :: Message.GameConfig
  , redPlayerId :: Message.PlayerId
  , blackPlayerId :: Message.PlayerId
  , redPlayer :: Message.Player
  , blackPlayer :: Message.Player
  -- | When the clocks were set the last time.
  , puttingTime :: Instant
  , timeLeft :: Clocks
  -- | All positions starting with the current one.
  , fields :: NonEmptyList Field
  , result :: Maybe Message.GameResult
  , drawOffer :: Maybe Message.Color
  }

fromServer
  :: Instant
  -> Message.GameId
  -> Message.Game
  -> Array Message.Move
  -> Maybe Message.Color
  -> Message.TimeLeft
  -> Maybe Message.GameResult
  -> OnlineGame
fromServer now gameId game moves drawOffer timeLeft result =
  { gameId
  , config: game.config
  , redPlayerId: game.redPlayerId
  , blackPlayerId: game.blackPlayerId
  , redPlayer: game.redPlayer
  , blackPlayer: game.blackPlayer
  , puttingTime: now
  , timeLeft: Clocks.fromMillis timeLeft
  , fields: Array.foldl
      (\fields { coordinate: { x, y }, player } -> putPoint (Tuple x y) (unwrap player) fields)
      (NonEmptyList.singleton $ Field.emptyField game.config.size.width game.config.size.height)
      moves
  , result
  , drawOffer
  }

-- | Puts a point on the current position. A point that can't be put is ignored,
-- | since our own points are put before the server confirms them.
putPoint :: Pos -> Player -> NonEmptyList Field -> NonEmptyList Field
putPoint pos player fields =
  Maybe.maybe fields (_ `NonEmptyList.cons` fields) $ Field.putPoint pos player $ NonEmptyList.head fields

-- | The color the given player has in the game, if they take part in it.
playerColor :: Maybe Message.PlayerId -> OnlineGame -> Maybe Player
playerColor playerId game
  | playerId == Just game.redPlayerId = Just Red
  | playerId == Just game.blackPlayerId = Just Black
  | otherwise = Nothing

-- | Whether it's the turn of the given player.
canPlay :: Maybe Message.PlayerId -> OnlineGame -> Boolean
canPlay playerId game =
  Maybe.isNothing game.result && playerColor playerId game == Just (Field.nextPlayer $ NonEmptyList.head game.fields)

winner :: OnlineGame -> Maybe Player
winner game = game.result >>= case _ of
  Message.WinGameResult color _ -> Just $ unwrap color
  Message.DrawGameResult _ -> Nothing
