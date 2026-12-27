-- | Viewing older positions of a game. It only affects what is on the screen:
-- | the game goes on from its latest position.
module History
  ( WithHistory
  , browse
  , isLatestShown
  , lastMove
  , progress
  , showMove
  , shownField
  , shownFields
  ) where

import Prelude

import Data.List.NonEmpty (NonEmptyList)
import Data.List.NonEmpty as NonEmptyList
import Data.Maybe (Maybe(..))
import Data.Maybe as Maybe
import Field (Field)

type WithHistory r =
  { -- | All positions starting with the latest one. The last one already has the
    -- | opening.
    fields :: NonEmptyList Field
  -- | The number of the move which is shown instead of the latest one. New moves
  -- | don't change it.
  , shownMove :: Maybe Int
  | r
  }

-- | The number of the latest move. The opening isn't counted.
lastMove :: forall r. WithHistory r -> Int
lastMove game = NonEmptyList.length game.fields - 1

isLatestShown :: forall r. WithHistory r -> Boolean
isLatestShown game = Maybe.isNothing game.shownMove

-- | Shows the position after the given move, or the closest one if there is no
-- | such move. The latest position keeps following new moves.
showMove :: forall r. Int -> WithHistory r -> WithHistory r
showMove number game =
  let
    move = max 0 number
  in
    game { shownMove = if move >= lastMove game then Nothing else Just move }

-- | Goes the given number of moves forward, or back if it's negative.
browse :: forall r. Int -> WithHistory r -> WithHistory r
browse offset game = showMove (Maybe.fromMaybe (lastMove game) game.shownMove + offset) game

-- | All positions starting with the one on the screen.
shownFields :: forall r. WithHistory r -> NonEmptyList Field
shownFields game = Maybe.fromMaybe game.fields do
  move <- game.shownMove
  NonEmptyList.fromList $ NonEmptyList.drop (lastMove game - move) game.fields

shownField :: forall r. WithHistory r -> Field
shownField = NonEmptyList.head <<< shownFields

-- | The move on the screen, if it's not the latest one.
progress :: forall r. WithHistory r -> Maybe { move :: Int, total :: Int }
progress game = game.shownMove <#> \move -> { move, total: lastMove game }
