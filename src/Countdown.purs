module Countdown
  ( countdown
  , idleCountdown
  ) where

import Prelude

import CSS as CSS
import Data.Int as Int
import Data.MediaType (MediaType(..))
import Data.Newtype (unwrap, wrap)
import Data.Time.Duration (Milliseconds(..))
import Halogen.HTML as HH
import Halogen.HTML.CSS as HCSS
import Halogen.HTML.Elements as HEl
import Halogen.HTML.Properties as HP

-- | An animation with the given name, duration, delay, timing function and
-- | number of iterations. `CSS.animation` calls its first time a delay, but
-- | writes it first, where CSS expects the duration.
animation :: String -> CSS.Time -> CSS.Time -> CSS.TimingFunction -> Int -> CSS.CSS
animation name duration delay timing iterations =
  CSS.animation
    (CSS.fromString name)
    duration
    timing
    delay
    (CSS.iterationCount $ Int.toNumber iterations)
    CSS.normalAnimationDirection
    CSS.forwards

-- | A running clock. It starts running only when the delay is over, and until
-- | then the delay is counted down next to it, described by the first parameter.
countdown :: String -> String -> Milliseconds -> Milliseconds -> HH.PlainHTML
countdown delayText name hold duration
  | hold <= Milliseconds 0.0 = activeCountdown name hold duration
  | otherwise =
      let
        before = "before-" <> name
        after = "after-" <> name
        visibility = CSS.key (CSS.fromString "visibility")
        -- Switches the visibility when the delay is over.
        switch class_ from to = do
          CSS.keyframesFromTo class_ (visibility from) (visibility to)
          (CSS.star CSS.& CSS.byClass class_) CSS.? animation class_ (CSS.ms $ unwrap hold) (CSS.ms 0.0) CSS.stepEnd 1
        classes = HP.classes <<< map wrap
      in
        HH.div
          [ classes [ "delayed-clock" ] ]
          [ HCSS.stylesheet do
              switch before "visible" "hidden"
              switch after "hidden" "visible"
          , HH.div [ classes [ before ] ] [ idleCountdown duration ]
          , HH.div [ classes [ after ] ] [ activeCountdown name hold duration ]
          , HH.div [ classes [ "clock-delay", before ], HP.title delayText ] [ activeCountdown ("delay-" <> name) (Milliseconds 0.0) hold ]
          ]

-- | The countdown starts running in `hold` milliseconds.
activeCountdown :: String -> Milliseconds -> Milliseconds -> HH.PlainHTML
activeCountdown name hold duration =
  let
    millisLeft = Int.round $ unwrap duration
    secsLeft = millisLeft / 1000
    minsLeft = secsLeft / 60
    secsRest = secsLeft `mod` 60
    millisRest = millisLeft `mod` 1000
    delay = unwrap hold + Int.toNumber ((secsRest - 60) * 1000 + millisRest)
    scope = "countdown-" <> name
    -- There might be several countdowns on the page.
    part class_ = (CSS.star CSS.& CSS.byClass scope) CSS.|* (CSS.star CSS.& CSS.byClass class_)
  in
    HH.div
      [ HP.class_ $ wrap scope
      , HCSS.style $ CSS.display CSS.flex
      ]
      [ HEl.style [ HP.type_ $ MediaType "text/css" ]
          [ HH.text
              " @property --minutes {    \
              \   syntax: \"<integer>\"; \
              \   inherits: false;       \
              \   initial-value: 0;      \
              \ }                        \
              \                          \
              \ @property --seconds {    \
              \   syntax: \"<integer>\"; \
              \   inherits: false;       \
              \   initial-value: 0;      \
              \ }                        "
          ]
      , HCSS.stylesheet do
          CSS.keyframesFromTo
            ("minutes-count-" <> name)
            (CSS.key (CSS.fromString "--minutes") (show $ minsLeft + 1))
            (CSS.key (CSS.fromString "--minutes") "0")
          CSS.keyframesFromTo
            ("seconds-count-" <> name)
            (CSS.key (CSS.fromString "--seconds") "60")
            (CSS.key (CSS.fromString "--seconds") "0")
          part "minutes" CSS.& CSS.pseudo ":after" CSS.? do
            CSS.key (CSS.fromString "counter-reset") "number var(--minutes)"
            animation ("minutes-count-" <> name) (CSS.sec $ Int.toNumber $ (minsLeft + 1) * 60) (CSS.ms (delay - 30000.0)) CSS.linear 1
            CSS.key (CSS.fromString "content") "counter(number, decimal-leading-zero)"
          part "seconds" CSS.& CSS.pseudo ":after" CSS.? do
            CSS.key (CSS.fromString "counter-reset") "number calc(mod(var(--seconds), 60))"
            animation ("seconds-count-" <> name) (CSS.sec 60.0) (CSS.ms (delay - 500.0)) CSS.linear (minsLeft + 1)
            CSS.key (CSS.fromString "content") "counter(number, decimal-leading-zero)"
      , HH.div [ HP.class_ $ wrap "minutes" ] []
      , HH.label_ [ HH.text ":" ]
      , HH.div [ HP.class_ $ wrap "seconds" ] []
      ]

idleCountdown :: Milliseconds -> HH.PlainHTML
idleCountdown duration =
  let
    millisLeft = Int.round $ unwrap duration
    secsLeft = millisLeft / 1000
    minsLeft = secsLeft / 60
    secsRest = secsLeft `mod` 60
  in
    HH.div
      [ HCSS.style $ CSS.display CSS.flex
      ]
      [ HH.label_ [ HH.text $ (if minsLeft < 10 then "0" else "") <> show minsLeft <> ":" <> (if secsRest < 10 then "0" else "") <> show secsRest ]
      ]
