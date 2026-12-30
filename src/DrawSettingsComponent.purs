module DrawSettingsComponent
  ( Input
  , Output(..)
  , drawSettingsComponent
  ) where

import Prelude

import BoardColors (BoardColors, defaultDarkColors, fromDrawSettings, withColors)
import Data.Array as Array
import Data.Foldable (traverse_)
import Data.Int as Int
import Data.List.NonEmpty (NonEmptyList)
import Data.List.NonEmpty as NonEmptyList
import Data.Maybe (maybe)
import Data.Number as Number
import Data.Tuple.Nested ((/\))
import DOM.HTML.Indexed.StepValue (StepValue(..))
import Effect.Aff.Class (class MonadAff)
import Field (Field)
import Field as Field
import FieldComponent (fieldComponent)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.HTML.Properties.ARIA as HPA
import Halogen.Hooks as Hooks
import Html (card, cls, fieldGroup, inputRow, page)
import Player (Player(..))
import Render (DrawSettings, defaultDrawSettings)
import Type.Proxy (Proxy(..))

type Input =
  { drawSettings :: DrawSettings
  , darkColors :: BoardColors
  -- | Whether the dark theme is used. The colors of the current theme are
  -- | shown and changed.
  , dark :: Boolean
  }

data Output = UpdateSettings { drawSettings :: DrawSettings, darkColors :: BoardColors }

_preview :: Proxy "preview"
_preview = Proxy

-- | A position to show off surroundings and points.
previewFields :: NonEmptyList Field
previewFields =
  Array.foldl
    ( \fields (coord /\ player) ->
        maybe fields (_ `NonEmptyList.cons` fields)
          $ Field.putPoint coord player
          $ NonEmptyList.head fields
    )
    (NonEmptyList.singleton $ Field.emptyField 10 10)
    [ -- Captured black points
      (3 /\ 3) /\ Black
    , (4 /\ 3) /\ Black
    , (3 /\ 4) /\ Black
    -- Capturing red points
    , (2 /\ 2) /\ Red
    , (3 /\ 2) /\ Red
    , (4 /\ 2) /\ Red
    , (5 /\ 3) /\ Red
    , (5 /\ 4) /\ Red
    , (4 /\ 5) /\ Red
    , (3 /\ 5) /\ Red
    , (2 /\ 4) /\ Red
    , (2 /\ 3) /\ Red
    -- Loose points
    , (7 /\ 7) /\ Red
    , (8 /\ 8) /\ Black
    , (1 /\ 8) /\ Black
    , (2 /\ 8) /\ Black
    ]

drawSettingsComponent :: forall query m. MonadAff m => H.Component query Input Output m
drawSettingsComponent =
  Hooks.component \{ outputToken } input -> Hooks.do
    settings /\ settingsId <- Hooks.useState input.drawSettings
    darkColors /\ darkColorsId <- Hooks.useState input.darkColors
    let
      set = Hooks.modify_ settingsId

      colors = if input.dark then darkColors else fromDrawSettings settings
      setColors f =
        if input.dark then Hooks.modify_ darkColorsId f
        else set \old -> withColors (f $ fromDrawSettings old) old

      number label value { min, max, step } onChange = inputRow label $ HH.input
        [ HP.type_ HP.InputNumber
        , HP.value value
        , HP.min min
        , HP.max max
        , HP.step $ Step step
        , HE.onValueInput onChange
        ]

      color label value onChange = inputRow label $ HH.input
        [ HP.type_ HP.InputColor
        , HP.value value
        , HE.onValueInput onChange
        ]

      checkbox label checked onChange = inputRow label $ HH.input
        [ HP.type_ HP.InputCheckbox
        , HP.checked checked
        , HE.onChecked onChange
        ]

    Hooks.pure $ page
      [ card "draw-settings" "Drawing settings"
          [ HH.div
              [ cls "draw-settings-columns" ]
              [ HH.div_
                  [ fieldGroup "Appearance"
                      [ number "Grid thickness" (show settings.gridThickness) { min: 1.0, max: 5.0, step: 1.0 }
                          $ traverse_ (\v -> set _ { gridThickness = v }) <<< Int.fromString
                      , number "Point radius" (show settings.pointRadius) { min: 0.1, max: 5.0, step: 0.1 }
                          $ traverse_ (\v -> set _ { pointRadius = v }) <<< Number.fromString
                      , number "Opacity" (show settings.fillingAlpha) { min: 0.0, max: 1.0, step: 0.1 }
                          $ traverse_ (\v -> set _ { fillingAlpha = v }) <<< Number.fromString
                      ]
                  , fieldGroup "Options"
                      [ checkbox "Full fill" settings.fullFill \v -> set _ { fullFill = v }
                      , checkbox "Extended fill" settings.extendedFill \v -> set _ { extendedFill = v }
                      , checkbox "Inner surroundings" settings.innerSurroundings \v -> set _ { innerSurroundings = v }
                      , checkbox "Horizontal reflection" settings.hReflection \v -> set _ { hReflection = v }
                      , checkbox "Vertical reflection" settings.vReflection \v -> set _ { vReflection = v }
                      ]
                  ]
              , HH.div_
                  [ fieldGroup (if input.dark then "Colors (dark theme)" else "Colors (light theme)")
                      [ color "Grid" colors.gridColor \v -> setColors _ { gridColor = v }
                      , HH.div
                          [ cls "player-colors" ]
                          [ color "First player" colors.redColor \v -> setColors _ { redColor = v }
                          , HH.button
                              [ cls "btn swap-colors"
                              , HP.type_ HP.ButtonButton
                              , HP.title "Swap colors"
                              , HPA.label "Swap colors"
                              , HE.onClick $ const $ setColors \old -> old { redColor = old.blackColor, blackColor = old.redColor }
                              ]
                              [ HH.text "⇅" ]
                          , color "Second player" colors.blackColor \v -> setColors _ { blackColor = v }
                          ]
                      ]
                  , fieldGroup "Coordinates"
                      [ checkbox "Top" settings.coordsTop \v -> set _ { coordsTop = v }
                      , checkbox "Right" settings.coordsRight \v -> set _ { coordsRight = v }
                      , checkbox "Bottom" settings.coordsBottom \v -> set _ { coordsBottom = v }
                      , checkbox "Left" settings.coordsLeft \v -> set _ { coordsLeft = v }
                      ]
                  ]
              , HH.div
                  [ cls "board preview" ]
                  [ HH.slot_ _preview unit fieldComponent { canvasId: "canvas", fields: previewFields, pointer: false, drawSettings: withColors colors settings } ]
              ]
          , HH.div
              [ cls "actions" ]
              [ HH.button
                  [ cls "btn btn-primary"
                  , HP.type_ HP.ButtonButton
                  , HE.onClick $ const $ Hooks.raise outputToken $ UpdateSettings { drawSettings: settings, darkColors }
                  ]
                  [ HH.text "Update settings" ]
              , HH.button
                  [ cls "btn"
                  , HP.type_ HP.ButtonButton
                  , HE.onClick $ const $ Hooks.put settingsId defaultDrawSettings *> Hooks.put darkColorsId defaultDarkColors
                  ]
                  [ HH.text "Reset to default" ]
              ]
          ]
      ]
