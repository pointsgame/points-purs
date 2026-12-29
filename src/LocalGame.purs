-- | A game played on a single device. Everything here is pure, so showing and
-- | saving the game is up to the caller.
module LocalGame
  ( LocalGame
  , PersistentConfig
  , PersistentLocalGame
  , PersistentMove
  , canPlay
  , configFromPersistent
  , continueFromShown
  , fromPersistent
  , isAITurn
  , play
  , start
  , toPersistent
  ) where

import Prelude

import Clocks (Clocks)
import Clocks as Clocks
import Data.Array as Array
import Data.DateTime.Instant (Instant)
import Data.DateTime.Instant as Instant
import Data.Foldable (foldl)
import Data.List as List
import Data.List.NonEmpty (NonEmptyList)
import Data.List.NonEmpty as NonEmptyList
import Data.Maybe (Maybe(..))
import Data.Maybe as Maybe
import Data.Newtype (unwrap, wrap)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Field (Field, Pos)
import Field as Field
import History as History
import Message (DrawReason(..), GameConfig, GameResult(..), WinReason(..))
import Message as Message
import Player (Player(..))

type LocalGame =
  { config :: GameConfig
  -- | The side the AI plays for.
  , ai :: Maybe Player
  -- | When the clocks were set the last time.
  , puttingTime :: Instant
  , timeLeft :: Clocks
  -- | All positions starting with the current one. The last one already has the
  -- | opening.
  , fields :: NonEmptyList Field
  -- | The number of the move which is shown instead of the latest one. New moves
  -- | don't change it.
  , shownMove :: Maybe Int
  , result :: Maybe GameResult
  }

-- | Games saved before other time controls appeared don't have one.
type PersistentConfig =
  { size :: Message.FieldSize
  , time :: { total :: Int, increment :: Int, control :: Maybe Message.TimeControl }
  , opening :: Message.Opening
  }

-- | A single placed point in a form that can be persisted.
type PersistentMove = { x :: Int, y :: Int, player :: String }

-- | A local game in a form that can be persisted. All positions are captured by
-- | the move sequence of the latest one (replayed against the field size from
-- | `config`) together with the number of opening moves, which make the initial
-- | field. `redo` is the number of moves after the shown one. It's called so
-- | since these moves used to be undone. The result isn't saved, since it's seen
-- | from the position.
type PersistentLocalGame =
  { config :: PersistentConfig
  , ai :: Maybe String
  , timeLeft :: { red :: Number, black :: Number }
  , moves :: Array PersistentMove
  , opening :: Maybe Int
  , redo :: Int
  }

-- | Starts a game with the given opening moves already on the field. They
-- | alternate between the players starting with the first one.
start :: Instant -> GameConfig -> Maybe Player -> Array Pos -> LocalGame
start now config ai openingMoves =
  { config
  , ai
  , puttingTime: now
  , timeLeft: Clocks.start config.time
  , fields: NonEmptyList.singleton $ Array.foldl
      (\field pos -> Maybe.fromMaybe field $ Field.putNextPoint pos field)
      (Field.emptyField config.size.width config.size.height)
      openingMoves
  , shownMove: Nothing
  , result: Nothing
  }

-- | The result of a game with the given latest position, if nothing can change it
-- | anymore.
groundedResult :: Field -> Maybe GameResult
groundedResult field
  | Field.isGameOver field = Just $ case Field.winner field of
      Just player -> WinGameResult (wrap player) GroundedWinReason
      Nothing -> DrawGameResult GroundedDrawReason
  | otherwise = Nothing

isAITurn :: LocalGame -> Boolean
isAITurn game = Maybe.isNothing game.result && game.ai == Just (Field.nextPlayer $ NonEmptyList.head game.fields)

-- | Whether a human can put a point now. It's possible only when the latest
-- | position is shown.
canPlay :: LocalGame -> Boolean
canPlay game = Maybe.isNothing game.result && History.isLatestShown game && not (isAITurn game)

-- | Puts a point of the current player, if it's allowed. The game might be
-- | finished by it.
play :: Pos -> Instant -> LocalGame -> Maybe LocalGame
play pos now game
  | Maybe.isJust game.result = Nothing
  | otherwise =
      let
        currentField = NonEmptyList.head game.fields
      in
        Field.putNextPoint pos currentField <#> \field -> game
          { puttingTime = now
          , timeLeft = Clocks.completeMove game.config.time (Field.nextPlayer currentField) (Instant.diff now game.puttingTime) game.timeLeft
          , fields = NonEmptyList.cons field game.fields
          , result = groundedResult field
          }

-- | Drops all moves after the shown one, so the game goes on from there.
continueFromShown :: Instant -> LocalGame -> Maybe LocalGame
continueFromShown now game = game.shownMove <#> \move ->
  let
    fields = History.shownFields game
    -- The positions where the dropped moves were made.
    positions = List.take (History.lastMove game - move) $ NonEmptyList.tail game.fields
  in
    game
      { puttingTime = now
      , timeLeft = foldl (\timeLeft field -> Clocks.takeIncrement game.config.time (Field.nextPlayer field) timeLeft) game.timeLeft positions
      , fields = fields
      , shownMove = Nothing
      , result = groundedResult $ NonEmptyList.head fields
      }

encodePlayer :: Player -> String
encodePlayer Red = "Red"
encodePlayer Black = "Black"

decodePlayer :: String -> Maybe Player
decodePlayer "Red" = Just Red
decodePlayer "Black" = Just Black
decodePlayer _ = Nothing

toPersistent :: LocalGame -> PersistentLocalGame
toPersistent game =
  { config: game.config { time { control = Just game.config.time.control } }
  , ai: encodePlayer <$> game.ai
  , timeLeft: { red: unwrap game.timeLeft.red, black: unwrap game.timeLeft.black }
  , moves:
      map (\(Tuple (Tuple x y) player) -> { x, y, player: encodePlayer player })
        $ Array.reverse
        $ Array.fromFoldable
        $ Field.moves
        $ NonEmptyList.head game.fields
  , opening: Just $ List.length $ Field.moves $ NonEmptyList.last game.fields
  , redo: Maybe.maybe 0 (History.lastMove game - _) game.shownMove
  }

configFromPersistent :: PersistentConfig -> GameConfig
configFromPersistent config = config { time { control = Maybe.fromMaybe Message.Fischer config.time.control } }

fromPersistent :: Instant -> PersistentLocalGame -> Maybe LocalGame
fromPersistent now persistent = do
  moves <- traverse (\move -> Tuple (Tuple move.x move.y) <$> decodePlayer move.player) persistent.moves
  let
    config = configFromPersistent persistent.config
    { before: openingMoves, after: gameMoves } = Array.splitAt (Maybe.fromMaybe 0 persistent.opening) moves
    putMove field (Tuple pos player) = Field.putPoint pos player field
    initialField = Array.foldl (\field move -> Maybe.fromMaybe field $ putMove field move)
      (Field.emptyField persistent.config.size.width persistent.config.size.height)
      openingMoves
    fields = Array.foldl
      ( \acc move ->
          Maybe.maybe acc (_ `NonEmptyList.cons` acc) $ putMove (NonEmptyList.head acc) move
      )
      (NonEmptyList.singleton initialField)
      gameMoves
  pure $ History.browse (-(max 0 persistent.redo))
    { config
    , ai: persistent.ai >>= decodePlayer
    , puttingTime: now
    , timeLeft: Clocks.nextMove config.time { red: wrap persistent.timeLeft.red, black: wrap persistent.timeLeft.black }
    , fields
    , shownMove: Nothing
    , result: groundedResult $ NonEmptyList.head fields
    }
