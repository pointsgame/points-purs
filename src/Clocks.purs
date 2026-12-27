-- | The time the players have left.
module Clocks
  ( Clocks
  , add
  , fromMillis
  , same
  , spend
  ) where

import Prelude

import Data.Int as Int
import Data.Time.Duration (Milliseconds(..))
import Player (Player(..))

type Clocks = { red :: Milliseconds, black :: Milliseconds }

fromMillis :: { red :: Int, black :: Int } -> Clocks
fromMillis { red, black } = { red: Milliseconds $ Int.toNumber red, black: Milliseconds $ Int.toNumber black }

-- | Both players have the same number of seconds.
same :: Int -> Clocks
same seconds = fromMillis { red: seconds * 1000, black: seconds * 1000 }

modify :: Player -> (Milliseconds -> Milliseconds) -> Clocks -> Clocks
modify Red f clocks = clocks { red = f clocks.red }
modify Black f clocks = clocks { black = f clocks.black }

-- | Takes the time from the player. The time never goes below zero.
spend :: Player -> Milliseconds -> Clocks -> Clocks
spend player (Milliseconds time) = modify player \(Milliseconds left) -> Milliseconds $ max 0.0 $ left - time

add :: Player -> Milliseconds -> Clocks -> Clocks
add player time = modify player (_ <> time)
