-- | A game played on a single device. Everything here is pure, so showing and
-- | saving the game is up to the caller.
module LocalGame
  ( LocalGame
  , PersistentConfig
  , PersistentLocalGame
  , PersistentMove
  , configFromPersistent
  , fromPersistent
  , isAITurn
  , play
  , redo
  , start
  , toPersistent
  , undo
  ) where

import Prelude

import Clocks (Clocks)
import Clocks as Clocks
import Data.Array as Array
import Data.DateTime.Instant (Instant)
import Data.DateTime.Instant as Instant
import Data.List (List(..))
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
import Message (GameConfig)
import Message as Message
import Player (Player(..))

type LocalGame =
  { config :: GameConfig
  -- | The side the AI plays for.
  , ai :: Maybe Player
  -- | When the clocks were set the last time.
  , puttingTime :: Instant
  , timeLeft :: Clocks
  -- | All positions starting with the current one.
  , fields :: NonEmptyList Field
  -- | The undone positions starting with the one to redo next.
  , redoFields :: List Field
  }

-- | Games saved before other time controls appeared don't have one.
type PersistentConfig =
  { size :: Message.FieldSize
  , time :: { total :: Int, increment :: Int, control :: Maybe Message.TimeControl }
  , opening :: Message.Opening
  }

-- | A single placed point in a form that can be persisted.
type PersistentMove = { x :: Int, y :: Int, player :: String }

-- | A local game in a form that can be persisted. The whole undo/redo history
-- | is captured by the deepest field's move sequence (replayed against the
-- | field size from `config`) together with the number of opening moves, which
-- | make the initial field and can't be undone, and the number of moves
-- | currently undone.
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
  , redoFields: Nil
  }

isAITurn :: LocalGame -> Boolean
isAITurn game = game.ai == Just (Field.nextPlayer $ NonEmptyList.head game.fields)

-- | Switches to the position after a move of the current player.
advance :: Instant -> Field -> List Field -> LocalGame -> LocalGame
advance now field redoFields game =
  let
    player = Field.nextPlayer $ NonEmptyList.head game.fields
  in
    game
      { puttingTime = now
      , timeLeft = Clocks.completeMove game.config.time player (Instant.diff now game.puttingTime) game.timeLeft
      , fields = NonEmptyList.cons field game.fields
      , redoFields = redoFields
      }

-- | Puts a point of the current player, if it's allowed.
play :: Pos -> Instant -> LocalGame -> Maybe LocalGame
play pos now game = Field.putNextPoint pos (NonEmptyList.head game.fields) <#> \field -> advance now field Nil game

-- | Takes back the last move. In a game with the AI its moves are taken back
-- | together with the ones they answer, so it's always the turn of a human
-- | afterwards.
undo :: Instant -> LocalGame -> Maybe LocalGame
undo now game = undoMove now game >>= \newGame -> if isAITurn newGame then undo now newGame else Just newGame

undoMove :: Instant -> LocalGame -> Maybe LocalGame
undoMove now game = case NonEmptyList.uncons game.fields of
  { head: field, tail: Cons previousField rest } -> Just game
    { puttingTime = now
    , timeLeft = Clocks.takeIncrement game.config.time (Field.nextPlayer previousField) game.timeLeft
    , fields = NonEmptyList.cons' previousField rest
    , redoFields = Cons field game.redoFields
    }
  _ -> Nothing

-- | The opposite of `undo`. It's the turn of the AI afterwards if its answer
-- | isn't known.
redo :: Instant -> LocalGame -> Maybe LocalGame
redo now game = redoMove now game <#> \newGame ->
  if isAITurn newGame then Maybe.fromMaybe newGame $ redo now newGame else newGame

redoMove :: Instant -> LocalGame -> Maybe LocalGame
redoMove now game = List.uncons game.redoFields <#> \{ head: field, tail: rest } -> advance now field rest game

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
        $ Maybe.fromMaybe (NonEmptyList.head game.fields)
        $ List.last game.redoFields
  , opening: Just $ List.length $ Field.moves $ NonEmptyList.last game.fields
  , redo: List.length game.redoFields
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
    allFields = Array.foldl
      ( \fields move ->
          Maybe.maybe fields (_ `NonEmptyList.cons` fields) $ putMove (NonEmptyList.head fields) move
      )
      (NonEmptyList.singleton initialField)
      gameMoves
    redoCount = clamp 0 (NonEmptyList.length allFields - 1) persistent.redo
  fields <- NonEmptyList.fromList $ NonEmptyList.drop redoCount allFields
  pure
    { config
    , ai: persistent.ai >>= decodePlayer
    , puttingTime: now
    , timeLeft: Clocks.nextMove config.time { red: wrap persistent.timeLeft.red, black: wrap persistent.timeLeft.black }
    , fields
    , redoFields: List.reverse $ NonEmptyList.take redoCount allFields
    }
