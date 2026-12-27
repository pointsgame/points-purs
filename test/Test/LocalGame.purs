module Test.LocalGame where

import Prelude

import Data.Argonaut (decodeJson, encodeJson)
import Data.DateTime.Instant (Instant)
import Data.DateTime.Instant as Instant
import Data.Either (hush)
import Data.List as List
import Data.List.NonEmpty as NonEmptyList
import Data.Maybe (Maybe(..), isNothing)
import Data.Time.Duration (Milliseconds(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Field as Field
import LocalGame (LocalGame)
import LocalGame as LocalGame
import Message (GameConfig, Opening(..), TimeControl(..))
import Player (Player(..))
import Test.Sgf (sgfSpec)
import Test.Spec (describe, it)
import Test.Spec.Assertions (shouldEqual)
import Test.Spec.Reporter.Console (consoleReporter)
import Test.Spec.Runner.Node (runSpecAndExitProcess)

at :: Number -> Maybe Instant
at = Instant.instant <<< Milliseconds

config :: GameConfig
config = { size: { width: 10, height: 10 }, time: { total: 60, increment: 5, control: Fischer }, opening: Cross }

-- | A game with 2 opening moves started at the zero moment.
newGame :: Maybe LocalGame
newGame = newGameWith config

newGameWith :: GameConfig -> Maybe LocalGame
newGameWith config' = at 0.0 <#> \now -> LocalGame.start now config' Nothing [ Tuple 4 4, Tuple 5 4 ]

delayGame :: Maybe LocalGame
delayGame = newGameWith config { time { control = Delay } }

play :: Int -> Int -> Number -> LocalGame -> Maybe LocalGame
play x y time game = at time >>= \now -> LocalGame.play (Tuple x y) now game

undo :: Number -> LocalGame -> Maybe LocalGame
undo time game = at time >>= \now -> LocalGame.undo now game

redo :: Number -> LocalGame -> Maybe LocalGame
redo time game = at time >>= \now -> LocalGame.redo now game

-- | The number of points on the field, the number of moves to redo and the clocks.
summary :: LocalGame -> { points :: Int, redo :: Int, red :: Milliseconds, black :: Milliseconds }
summary game =
  { points: List.length $ Field.moves $ NonEmptyList.head game.fields
  , redo: List.length game.redoFields
  , red: game.timeLeft.red
  , black: game.timeLeft.black
  }

main :: Effect Unit
main = runSpecAndExitProcess [ consoleReporter ] $ sgfSpec *> describe "local game" do
  it "spends time and adds the increment to the player who moved" do
    (summary <$> (newGame >>= play 0 0 2000.0 >>= play 1 0 5000.0)) `shouldEqual`
      Just { points: 4, redo: 0, red: Milliseconds 63000.0, black: Milliseconds 62000.0 }

  it "never has negative time" do
    (summary <$> (newGame >>= play 0 0 100000.0)) `shouldEqual`
      Just { points: 3, redo: 0, red: Milliseconds 5000.0, black: Milliseconds 60000.0 }

  it "doesn't charge the delay" do
    (_.timeLeft <$> (delayGame >>= play 0 0 2000.0 >>= play 1 0 15000.0)) `shouldEqual`
      Just { red: Milliseconds 60000.0, black: Milliseconds 52000.0, delay: Milliseconds 5000.0 }

  it "keeps the clocks when a move with a delay is undone" do
    (_.timeLeft <$> (delayGame >>= play 0 0 15000.0 >>= undo 16000.0)) `shouldEqual`
      Just { red: Milliseconds 50000.0, black: Milliseconds 60000.0, delay: Milliseconds 5000.0 }

  it "restores the time control" do
    let
      restored saved = do
        now <- at 9000.0
        saved >>= decodeJson >>> hush >>= LocalGame.fromPersistent now
      game = delayGame >>= play 0 0 15000.0
      json = game <#> LocalGame.toPersistent >>> encodeJson
      -- What was saved before there were other time controls.
      oldJson = newGame <#> LocalGame.toPersistent >>> \persistent -> encodeJson
        { config:
            { size: persistent.config.size
            , time: { total: persistent.config.time.total, increment: persistent.config.time.increment }
            , opening: persistent.config.opening
            }
        , ai: persistent.ai
        , timeLeft: persistent.timeLeft
        , moves: persistent.moves
        , opening: persistent.opening
        , redo: persistent.redo
        }
    (_.config <$> restored json) `shouldEqual` (_.config <$> game)
    (_.timeLeft <$> restored json) `shouldEqual` (_.timeLeft <$> game)
    (_.config <$> restored oldJson) `shouldEqual` Just config

  it "rejects occupied places" do
    (newGame >>= play 4 4 1000.0) `shouldSatisfy'` isNothing

  it "undoes a move with its increment" do
    (summary <$> (newGame >>= play 0 0 2000.0 >>= undo 3000.0)) `shouldEqual`
      Just { points: 2, redo: 1, red: Milliseconds 58000.0, black: Milliseconds 60000.0 }

  it "doesn't undo the opening" do
    (newGame >>= undo 1000.0) `shouldSatisfy'` isNothing

  it "redoes moves in order" do
    let game = newGame >>= play 0 0 0.0 >>= play 1 0 0.0
    (NonEmptyList.head <<< _.fields <$> (game >>= undo 0.0 >>= undo 0.0 >>= redo 0.0 >>= redo 0.0) <#> Field.moves)
      `shouldEqual` (NonEmptyList.head <<< _.fields <$> game <#> Field.moves)

  it "forgets undone moves after a new one" do
    (summary <$> (newGame >>= play 0 0 0.0 >>= undo 0.0 >>= play 1 1 0.0) <#> _.redo) `shouldEqual` Just 0

  it "undoes and redoes moves together with the answers of the AI" do
    let
      -- The human plays first, and the last move isn't answered yet.
      game = newGame <#> _ { ai = Just Black } >>= play 0 0 0.0 >>= play 1 0 0.0 >>= play 2 0 0.0 >>= play 3 0 0.0 >>= play 4 0 0.0
      points steps = _.points <<< summary <$> (game >>= steps)
    points (undo 0.0) `shouldEqual` Just 6
    points (undo 0.0 >=> undo 0.0) `shouldEqual` Just 4
    points (undo 0.0 >=> undo 0.0 >=> redo 0.0) `shouldEqual` Just 6
    points (undo 0.0 >=> redo 0.0) `shouldEqual` Just 7
    (LocalGame.isAITurn <$> (game >>= undo 0.0 >>= redo 0.0)) `shouldEqual` Just true

  it "doesn't undo the first move of the AI" do
    let game = newGame <#> _ { ai = Just Red } >>= play 0 0 0.0
    (game >>= undo 0.0) `shouldSatisfy'` isNothing

  it "is restored from json with its history" do
    let
      -- 2 moves are taken back.
      game = newGame <#> _ { ai = Just Black } >>= play 0 0 1000.0 >>= play 1 0 2000.0 >>= play 2 0 3000.0 >>= play 3 0 3000.0 >>= undo 3000.0
      restored = do
        persistent <- game <#> LocalGame.toPersistent >>> encodeJson
        now <- at 9000.0
        hush (decodeJson persistent) >>= LocalGame.fromPersistent now
    (summary <$> restored) `shouldEqual` (summary <$> game)
    (summary <$> restored <#> _.redo) `shouldEqual` Just 2
    (_.ai <$> restored) `shouldEqual` Just (Just Black)
    (summary <$> (restored >>= undo 9000.0) <#> _.points) `shouldEqual` Just 2
    (restored >>= undo 9000.0 >>= undo 9000.0) `shouldSatisfy'` isNothing
  where
  -- Games can't be shown.
  shouldSatisfy' value predicate = predicate value `shouldEqual` true
