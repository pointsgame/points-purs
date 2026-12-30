module Sgf
  ( fieldsToSgf
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldMap)
import Data.List as List
import Data.List.NonEmpty as NonEmptyList
import Data.String as String
import Data.String.CodeUnits (singleton) as SCU
import Data.Char (fromCharCode)
import Data.Maybe as Maybe
import Data.Tuple (Tuple(..))
import Field as Field
import Player as Player

posToSgf :: Field.Pos -> String
posToSgf (Tuple x y) =
  let
    -- Small letters go first, then the capital ones.
    toChar n = Maybe.fromMaybe 'a' $ fromCharCode $ if n > 25 then n + 39 else n + 97
  in
    SCU.singleton (toChar x) <> SCU.singleton (toChar y)

chainToSgf :: Field.Chain -> String
chainToSgf chain = foldMap posToSgf $ NonEmptyList.toList chain

-- | The points already on the initial field, i.e. the opening, are written as
-- | setup points rather than moves.
fieldsToSgf :: NonEmptyList.NonEmptyList Field.Field -> String
fieldsToSgf fields =
  let
    fieldsArray = Array.reverse $ Array.fromFoldable fields
    initialField = NonEmptyList.last fields
    w = Field.width initialField
    h = Field.height initialField
    header = "(;GM[40]SZ[" <> show w <> ":" <> show h <> "]RU[russian]"
    playerToSgf = case _ of
      Player.Red -> "B"
      Player.Black -> "W"
    initialMoves = Array.reverse $ Array.fromFoldable $ Field.moves initialField
    setup player = case Array.filter (\(Tuple _ player') -> player' == player) initialMoves of
      [] -> ""
      moves -> "A" <> playerToSgf player <> foldMap (\(Tuple pos _) -> "[" <> posToSgf pos <> "]") moves
    moveEntries = Array.mapMaybe identity $ Array.mapWithIndex
      ( \i field ->
          if i == 0 then Maybe.Nothing
          else
            let
              moves = Field.moves field
              chains = Field.lastSurroundChains field
            in
              case List.head moves of
                Maybe.Nothing -> Maybe.Nothing
                Maybe.Just (Tuple pos player) ->
                  let
                    color = playerToSgf player
                    chainsStr = case chains of
                      List.Nil -> ""
                      _ -> "." <> String.joinWith "" (Array.fromFoldable $ map chainToSgf chains)
                  in
                    Maybe.Just $ ";" <> color <> "[" <> posToSgf pos <> chainsStr <> "]"
      )
      fieldsArray
  in
    -- The first player's points go first, so that whoever reads them in order
    -- gets the turn right.
    header <> setup Player.Red <> setup Player.Black <> String.joinWith "" moveEntries <> ")"
