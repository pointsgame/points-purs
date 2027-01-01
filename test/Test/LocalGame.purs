module Test.LocalGame where

import Prelude

import Data.Argonaut (decodeJson, encodeJson)
import Data.DateTime.Instant (Instant)
import Data.DateTime.Instant as Instant
import Data.Either (hush)
import Data.List as List
import Data.List.NonEmpty as NonEmptyList
import Data.Maybe (Maybe(..), isNothing)
import Data.Newtype (wrap)
import Data.Time.Duration (Milliseconds(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Field as Field
import History as History
import LocalGame (LocalGame)
import LocalGame as LocalGame
import Message (GameConfig, GameResult(..), Opening(..), TimeControl(..), WinReason(..))
import Player (Player(..))
import Test.OnlineGame (onlineGameSpec)
import Test.Sgf (sgfSpec)
import Test.Spec (describe, it)
import Test.Spec.Assertions (shouldEqual)
import Test.Spec.Reporter.Console (consoleReporter)
import Test.Spec.Runner.Node (runSpecAndExitProcess)
import Test.Translations (translationsSpec)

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

-- | Takes back the given number of moves.
takeBack :: Int -> Number -> LocalGame -> Maybe LocalGame
takeBack count time game = at time >>= \now -> LocalGame.continueFromShown now $ History.browse (-count) game

-- | Saves the game and loads it back.
restore :: LocalGame -> Maybe LocalGame
restore game = at 9000.0 >>= \now -> hush (decodeJson $ encodeJson $ LocalGame.toPersistent game) >>= LocalGame.fromPersistent now

-- | A game where the first player is about to surround a point with a chain
-- | connected to the edge. The second player has nothing on the edge.
groundingGame :: Maybe Player -> Maybe LocalGame
groundingGame ai = at 0.0
  <#> (\now -> LocalGame.start now config ai [ Tuple 2 0, Tuple 2 1 ])
  >>= play 1 1 0.0
  >>= play 6 6 0.0
  >>= play 1 0 0.0
  >>= play 7 7 0.0
  >>= play 1 2 0.0
  >>= play 8 6 0.0
  >>= play 2 2 0.0
  >>= play 6 8 0.0

-- | The number of points on the field, the shown move and the clocks.
summary :: LocalGame -> { points :: Int, shown :: Maybe Int, red :: Milliseconds, black :: Milliseconds }
summary game =
  { points: List.length $ Field.moves $ NonEmptyList.head game.fields
  , shown: game.shownMove
  , red: game.timeLeft.red
  , black: game.timeLeft.black
  }

main :: Effect Unit
main = runSpecAndExitProcess [ consoleReporter ] $ sgfSpec *> onlineGameSpec *> translationsSpec *> describe "local game" do
  it "spends time and adds the increment to the player who moved" do
    (summary <$> (newGame >>= play 0 0 2000.0 >>= play 1 0 5000.0)) `shouldEqual`
      Just { points: 4, shown: Nothing, red: Milliseconds 63000.0, black: Milliseconds 62000.0 }

  it "never has negative time" do
    (summary <$> (newGame >>= play 0 0 100000.0)) `shouldEqual`
      Just { points: 3, shown: Nothing, red: Milliseconds 5000.0, black: Milliseconds 60000.0 }

  it "finishes when nothing can change the result" do
    let
      -- The first player surrounds a point having nothing to lose.
      game = groundingGame Nothing
      finished = game >>= play 3 1 0.0
    (_.result <$> game) `shouldEqual` Just Nothing
    (_.result <$> finished) `shouldEqual` Just (Just $ WinGameResult (wrap Red) GroundedWinReason)
    (finished >>= play 9 9 0.0) `shouldSatisfy'` isNothing
    (LocalGame.canPlay <$> finished) `shouldEqual` Just false
    (LocalGame.isAITurn <$> (groundingGame (Just Black) >>= play 3 1 0.0)) `shouldEqual` Just false
    (_.result <$> (finished >>= restore)) `shouldEqual` (_.result <$> finished)
    -- The last move can be changed.
    (_.result <$> (finished >>= takeBack 1 0.0)) `shouldEqual` Just Nothing

  it "doesn't charge the delay" do
    (_.timeLeft <$> (delayGame >>= play 0 0 2000.0 >>= play 1 0 15000.0)) `shouldEqual`
      Just { red: Milliseconds 60000.0, black: Milliseconds 52000.0, delay: Milliseconds 5000.0 }

  it "keeps the clocks when a move with a delay is taken back" do
    (_.timeLeft <$> (delayGame >>= play 0 0 15000.0 >>= takeBack 1 16000.0)) `shouldEqual`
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

  it "takes back moves with their increments" do
    (summary <$> (newGame >>= play 0 0 2000.0 >>= takeBack 1 3000.0)) `shouldEqual`
      Just { points: 2, shown: Nothing, red: Milliseconds 58000.0, black: Milliseconds 60000.0 }
    (summary <$> (newGame >>= play 0 0 2000.0 >>= play 1 0 5000.0 >>= play 2 0 6000.0 >>= takeBack 2 7000.0)) `shouldEqual`
      Just { points: 3, shown: Nothing, red: Milliseconds 62000.0, black: Milliseconds 57000.0 }

  it "doesn't take back the opening" do
    (newGame >>= takeBack 1 1000.0) `shouldSatisfy'` isNothing

  it "has nothing to drop on the latest move" do
    (newGame >>= play 0 0 0.0 >>= takeBack 0 0.0) `shouldSatisfy'` isNothing

  it "isn't changed by viewing its history" do
    let game = newGame >>= play 0 0 2000.0 >>= play 1 0 5000.0
    (summary <<< History.browse (-2) <$> game) `shouldEqual` (summary >>> _ { shown = Just 0 } <$> game)

  it "allows a human to play only on the latest move in their turn" do
    let game = newGame <#> _ { ai = Just Black } >>= play 0 0 0.0 >>= play 1 0 0.0
    (LocalGame.canPlay <$> game) `shouldEqual` Just true
    (LocalGame.canPlay <<< History.browse (-2) <$> game) `shouldEqual` Just false
    (LocalGame.canPlay <$> (game >>= play 2 0 0.0)) `shouldEqual` Just false

  it "keeps the shown move when the AI answers" do
    let game = newGame <#> _ { ai = Just Black } >>= play 0 0 0.0 <#> History.browse (-1) >>= play 1 0 0.0
    (_.shown <<< summary <$> game) `shouldEqual` Just (Just 0)
    (History.lastMove <$> game) `shouldEqual` Just 2

  it "can be continued when it's the turn of the AI" do
    let game = newGame <#> _ { ai = Just Black } >>= play 0 0 0.0 >>= play 1 0 0.0 >>= takeBack 1 0.0
    (LocalGame.isAITurn <$> game) `shouldEqual` Just true

  it "is restored from json with its history" do
    let
      -- 2 moves after the shown one.
      game = newGame <#> _ { ai = Just Black } >>= play 0 0 1000.0 >>= play 1 0 2000.0 >>= play 2 0 3000.0 >>= play 3 0 3000.0 <#> History.browse (-2)
      restored = do
        persistent <- game <#> LocalGame.toPersistent >>> encodeJson
        now <- at 9000.0
        hush (decodeJson persistent) >>= LocalGame.fromPersistent now
    (summary <$> restored) `shouldEqual` (summary <$> game)
    (_.shownMove <$> restored) `shouldEqual` Just (Just 2)
    (History.lastMove <$> restored) `shouldEqual` Just 4
    (_.ai <$> restored) `shouldEqual` Just (Just Black)
    (_.points <<< summary <$> (restored >>= takeBack 2 9000.0)) `shouldEqual` Just 2
  where
  -- Games can't be shown.
  shouldSatisfy' value predicate = predicate value `shouldEqual` true
