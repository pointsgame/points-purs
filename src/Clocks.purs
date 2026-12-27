-- | The time the players have left.
module Clocks
  ( Clocks
  , PlayerClocks
  , completeMove
  , fromMillis
  , nextMove
  , spend
  , start
  , takeIncrement
  ) where

import Prelude

import Data.Int as Int
import Data.Newtype (unwrap)
import Data.Time.Duration (Milliseconds(..))
import Message (GameTime, TimeControl(..), TimeLeft)
import Player (Player(..))

type PlayerClocks r = (red :: Milliseconds, black :: Milliseconds | r)

type Clocks = Record
  ( PlayerClocks
      -- | What is left of the delay for the player to move. Their clock doesn't
      -- | run until it's over.
      (delay :: Milliseconds)
  )

seconds :: Int -> Milliseconds
seconds value = Milliseconds $ Int.toNumber value * 1000.0

fromMillis :: TimeLeft -> Clocks
fromMillis { red, black, delay } = { red: millis red, black: millis black, delay: millis delay }
  where
  millis = Milliseconds <<< Int.toNumber

start :: GameTime -> Clocks
start time = nextMove time { red: seconds time.total, black: seconds time.total }

-- | The clocks when a new move begins, with the whole delay ahead.
nextMove :: forall r. GameTime -> Record (PlayerClocks r) -> Clocks
nextMove time { red, black } =
  { red
  , black
  , delay: case time.control of
      Fischer -> Milliseconds 0.0
      Delay -> seconds time.increment
  }

modify :: Player -> (Milliseconds -> Milliseconds) -> Clocks -> Clocks
modify Red f clocks = clocks { red = f clocks.red }
modify Black f clocks = clocks { black = f clocks.black }

subtract' :: Milliseconds -> Milliseconds -> Milliseconds
subtract' time left = Milliseconds $ max 0.0 $ unwrap left - unwrap time

-- | Takes the time of a move from the player to move: first from the delay,
-- | then from the clock. The time never goes below zero.
spend :: Player -> Milliseconds -> Clocks -> Clocks
spend player time clocks =
  modify player (subtract' $ subtract' clocks.delay time) clocks { delay = subtract' time clocks.delay }

increment :: GameTime -> Milliseconds
increment time = case time.control of
  Fischer -> seconds time.increment
  Delay -> Milliseconds 0.0

-- | The clocks after the player made a move that took the given time.
completeMove :: GameTime -> Player -> Milliseconds -> Clocks -> Clocks
completeMove time player elapsed = nextMove time <<< modify player (_ <> increment time) <<< spend player elapsed

-- | The clocks after a move of the player is taken back. The time spent on it
-- | isn't returned, but there is no increment for it anymore.
takeIncrement :: GameTime -> Player -> Clocks -> Clocks
takeIncrement time player = nextMove time <<< modify player (subtract' $ increment time)
