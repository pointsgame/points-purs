module ConfigMeta
  ( configMeta
  ) where

import Prelude

import Halogen.HTML as HH
import Message as Message

openingSymbol :: Message.Opening -> String
openingSymbol Message.Cross = "x"
openingSymbol Message.TripleCross = "𝈛"
openingSymbol Message.QuadrupleCross = "⁜"
openingSymbol Message.Custom = "✎"

-- | The size with the opening and whatever else is given, and the time.
configMeta :: forall w i. Message.GameConfig -> Array (HH.HTML w i) -> Array (HH.HTML w i)
configMeta { size, time, opening } extra =
  let
    minutes = time.total / 60
    seconds = time.total `mod` 60
    pad = if seconds < 10 then "0" else ""
    controlSymbol = case time.control of
      Message.Fischer -> "+"
      Message.Delay -> "d"
  in
    [ HH.text $ show size.width <> "x" <> show size.height <> "|" <> openingSymbol opening ] <> extra <>
      [ HH.br_
      , HH.text $ show minutes <> ":" <> pad <> show seconds <> controlSymbol <> show time.increment
      ]
