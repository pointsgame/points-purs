-- | The forms of words that go after a number.
module Translations.Plural
  ( Forms
  , eastSlavic
  , polish
  ) where

import Prelude

-- | For numbers like 1, 2 and 5.
type Forms = { one :: String, few :: String, many :: String }

-- | Belarusian, Russian and Ukrainian. The last digit matters: 21 is like 1.
eastSlavic :: Int -> Forms -> String
eastSlavic count forms
  | count `mod` 10 == 1 && count `mod` 100 /= 11 = forms.one
  | isFew count = forms.few
  | otherwise = forms.many

-- | Only 1 itself is singular.
polish :: Int -> Forms -> String
polish count forms
  | count == 1 = forms.one
  | isFew count = forms.few
  | otherwise = forms.many

isFew :: Int -> Boolean
isFew count = between 2 4 (count `mod` 10) && not (between 12 14 $ count `mod` 100)
