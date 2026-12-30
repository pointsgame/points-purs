module Test.Sgf where

import Prelude

import Data.Array as Array
import Data.DateTime.Instant as Instant
import Data.Foldable (for_)
import Data.List.NonEmpty as NonEmptyList
import Data.Maybe (Maybe(..))
import Data.Newtype (wrap)
import Data.Time.Duration (Milliseconds(..))
import Data.Tuple (Tuple(..))
import Effect.Class (liftEffect)
import LocalGame as LocalGame
import Message (GameConfig, Opening(..), TimeControl(..))
import OnlineGame as OnlineGame
import Opening as Opening
import Player (Player(..))
import Sgf (fieldsToSgf)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)

config :: GameConfig
config = { size: { width: 39, height: 32 }, time: { total: 60, increment: 5, control: Fischer }, opening: Cross }

sgf :: String
sgf = "(;GM[40]SZ[39:32]RU[russian]AB[zp][Aq]AW[zq][Ap];B[aa];W[MF])"

sgfSpec :: Spec Unit
sgfSpec = describe "sgf" do
  let opening = [ Tuple 25 15, Tuple 25 16, Tuple 26 16, Tuple 26 15 ]

  it "writes the opening of a local game as setup points" do
    let
      game = do
        now <- Instant.instant $ Milliseconds 0.0
        LocalGame.play (Tuple 0 0) now (LocalGame.start now config Nothing opening) >>= LocalGame.play (Tuple 38 31) now
    (fieldsToSgf <<< _.fields <$> game) `shouldEqual` Just sgf

  it "writes the opening of an online game as setup points" do
    let
      player = { nickname: "", rating: 0.0, deviation: 0.0, volatility: 0.0, bot: false }
      moves =
        Array.mapWithIndex
          (\i (Tuple x y) -> { coordinate: { x, y }, player: wrap $ if i `mod` 2 == 0 then Red else Black })
          $ opening <> [ Tuple 0 0, Tuple 38 31 ]
      game = Instant.instant (Milliseconds 0.0) <#> \now -> OnlineGame.fromServer now ""
        { redPlayerId: "", blackPlayerId: "", redPlayer: player, blackPlayer: player, config }
        moves
        Nothing
        { red: 0, black: 0, delay: 0 }
        Nothing
    (fieldsToSgf <<< _.fields <$> game) `shouldEqual` Just sgf
    (NonEmptyList.length <<< _.fields <$> game) `shouldEqual` Just 3

  it "knows how many moves the openings have" do
    for_ [ Cross, TripleCross, QuadrupleCross ] \kind -> do
      moves <- liftEffect $ Opening.moves kind 39 32
      Array.length moves `shouldEqual` Opening.movesCount kind
