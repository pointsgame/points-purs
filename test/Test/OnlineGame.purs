module Test.OnlineGame where

import Prelude

import Data.Array as Array
import Data.DateTime.Instant as Instant
import Data.List as List
import Data.List.NonEmpty as NonEmptyList
import Data.Maybe (Maybe(..))
import Data.Newtype (wrap)
import Data.Time.Duration (Milliseconds(..))
import Data.Tuple (Tuple(..))
import Field as Field
import History as History
import Message (Opening(..), TimeControl(..))
import OnlineGame (OnlineGame)
import OnlineGame as OnlineGame
import Player (Player(..))
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)

-- | A game with an opening and 3 moves, so it's the turn of the second player.
newGame :: Maybe OnlineGame
newGame = Instant.instant (Milliseconds 0.0) <#> \now ->
  let
    player nickname = { nickname, rating: 0.0, deviation: 0.0, volatility: 0.0, bot: false }
    move x y color = { coordinate: { x, y }, player: wrap color }
    config = { size: { width: 39, height: 32 }, time: { total: 60, increment: 5, control: Fischer }, opening: Cross }
    game = { redPlayerId: "red", blackPlayerId: "black", redPlayer: player "red", blackPlayer: player "black", config }
    moves =
      [ move 25 15 Red, move 25 16 Black, move 26 16 Red, move 26 15 Black ]
        <> [ move 0 0 Red, move 1 0 Black, move 2 0 Red ]
  in
    OnlineGame.fromServer now "game" game moves Nothing { red: 60000, black: 60000, delay: 0 } Nothing

shownPoints :: OnlineGame -> Int
shownPoints = List.length <<< Field.moves <<< History.shownField

times :: Int -> (OnlineGame -> OnlineGame) -> OnlineGame -> OnlineGame
times count f game = Array.foldl (\acc _ -> f acc) game $ Array.replicate count unit

onlineGameSpec :: Spec Unit
onlineGameSpec = describe "online game history" do
  let
    previous = History.browse (-1)
    next = History.browse 1
    putPoint game = game { fields = OnlineGame.putPoint (Tuple 3 0) Black game.fields }

  it "shows the latest move by default" do
    (_.shownMove <$> newGame) `shouldEqual` Just Nothing
    (shownPoints <$> newGame) `shouldEqual` Just 7

  it "goes back until the opening and keeps the whole game" do
    let game = times 10 previous <$> newGame
    (_.shownMove <$> game) `shouldEqual` Just (Just 0)
    (shownPoints <$> game) `shouldEqual` Just 4
    (History.lastMove <$> game) `shouldEqual` Just 3

  it "goes forward until the latest move" do
    (_.shownMove <<< next <<< times 2 previous <$> newGame) `shouldEqual` Just (Just 2)
    (_.shownMove <<< times 5 next <<< times 2 previous <$> newGame) `shouldEqual` Just Nothing

  it "keeps showing the same move when a new one is made" do
    let game = putPoint <<< previous <$> newGame
    (shownPoints <$> game) `shouldEqual` Just 6
    (History.lastMove <$> game) `shouldEqual` Just 4
    (shownPoints <<< putPoint <$> newGame) `shouldEqual` Just 8

  it "allows to play only on the latest move" do
    let canPlay = OnlineGame.canPlay (Just "black")
    (canPlay <$> newGame) `shouldEqual` Just true
    (canPlay <<< previous <$> newGame) `shouldEqual` Just false
    -- It's the turn of the same player there.
    (canPlay <<< times 2 previous <$> newGame) `shouldEqual` Just false
    (canPlay <<< next <<< previous <$> newGame) `shouldEqual` Just true

  it "has nothing to show before the first move" do
    let game = newGame <#> \g -> g { fields = NonEmptyList.singleton $ NonEmptyList.last g.fields }
    (_.shownMove <<< previous <$> game) `shouldEqual` Just Nothing

  it "starts from a custom position with any order of moves" do
    let
      player = { nickname: "", rating: 0.0, deviation: 0.0, volatility: 0.0, bot: false }
      config = { size: { width: 39, height: 32 }, time: { total: 60, increment: 5, control: Fischer }, opening: Custom }
      move x y color = { coordinate: { x, y }, player: wrap color }
      moves = [ move 5 5 Red, move 4 5 Black, move 6 5 Black, move 5 4 Black, move 5 6 Black, move 8 8 Red ]
      start positionMoves = Instant.instant (Milliseconds 0.0) <#> \now -> OnlineGame.fromServer now ""
        { redPlayerId: "red", blackPlayerId: "black", redPlayer: player, blackPlayer: player, config }
        positionMoves
        Nothing
        { red: 0, black: 0, delay: 0 }
        Nothing
      game = start moves
    (shownPoints <$> game) `shouldEqual` Just 6
    (Field.scoreBlack <<< History.shownField <$> game) `shouldEqual` Just 1
    (OnlineGame.canPlay (Just "black") <$> game) `shouldEqual` Just true
    (OnlineGame.canPlay (Just "red") <$> game) `shouldEqual` Just false
    (OnlineGame.canPlay (Just "red") <$> start []) `shouldEqual` Just true
