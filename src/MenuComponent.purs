module MenuComponent
  ( Input
  , Output(..)
  , menuComponent
  ) where

import Prelude

import Config (testBuild)
import Data.Foldable (foldMap)
import Data.Maybe (Maybe, isJust)
import Data.Newtype (wrap)
import Data.Tuple.Nested ((/\))
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.HTML.Properties.ARIA as HPA
import Halogen.Hooks as Hooks
import Halogen.Svg.Attributes as SA
import Halogen.Svg.Elements as SE
import Html (cls)
import Message as Message
import Web.UIEvent.KeyboardEvent as KeyboardEvent

type Input =
  { player :: Maybe Message.Player
  -- | Whether there is a game to save.
  , canSave :: Boolean
  , sound :: Boolean
  }

data Output
  = SignIn Boolean
  | SignInTest String
  | SignOut
  | OpenDrawSettings
  | SaveSgf
  | SetSound Boolean

popoverId :: String
popoverId = "menu-list"

menuComponent :: forall query m. MonadAff m => H.Component query Input Output m
menuComponent = Hooks.component \{ outputToken } { player, canSave, sound } -> Hooks.do
  rememberMe /\ rememberMeId <- Hooks.useState true
  testName /\ testNameId <- Hooks.useState ""
  let
    -- The browser opens and closes the popover by itself, also on a click
    -- outside of it and on Escape.
    item label disabled output =
      HH.button
        [ cls "menu-item"
        , HP.type_ HP.ButtonButton
        , HP.disabled disabled
        , HP.attr (wrap "popovertarget") popoverId
        , HP.attr (wrap "popovertargetaction") "hide"
        , HE.onClick $ const $ Hooks.raise outputToken output
        ]
        [ HH.text label ]

    checkbox label checked onChange =
      HH.label
        [ cls "menu-checkbox" ]
        [ HH.input
            [ HP.type_ HP.InputCheckbox
            , HP.checked checked
            , HE.onChecked onChange
            ]
        , HH.text label
        ]

    signIn =
      if testBuild then
        HH.input
          [ HP.type_ HP.InputText
          , HP.placeholder "Name"
          , HP.value testName
          , HE.onValueInput $ Hooks.put testNameId
          , HE.onKeyDown \e -> when (KeyboardEvent.key e == "Enter") $ Hooks.raise outputToken $ SignInTest testName
          ]
      else item "Sign in" false $ SignIn rememberMe

    accountItems =
      if isJust player then
        [ item "Sign out" false SignOut ]
      else
        [ signIn
        , checkbox "Remember me" rememberMe $ Hooks.put rememberMeId
        ]

  Hooks.pure $ HH.div
    [ cls "menu" ]
    [ HH.button
        [ cls "menu-trigger"
        , HP.type_ HP.ButtonButton
        , HPA.label "Menu"
        , HP.attr (wrap "popovertarget") popoverId
        ]
        $ foldMap (\{ nickname } -> [ HH.span [ cls "menu-player" ] [ HH.text nickname ] ]) player
            <> [ HH.fromPlainHTML hamburger ]
    , HH.div
        [ HP.id popoverId
        , cls "menu-list"
        , HP.attr (wrap "popover") "auto"
        ]
        $ accountItems <>
            [ HH.hr_
            , checkbox "Sound" sound $ Hooks.raise outputToken <<< SetSound
            , item "Drawing settings" false OpenDrawSettings
            , item "Save SGF" (not canSave) SaveSgf
            ]
    ]

hamburger :: HH.PlainHTML
hamburger =
  let
    line name y = SE.line
      [ SA.classes [ wrap name ]
      , SA.x1 4.0
      , SA.y1 y
      , SA.x2 28.0
      , SA.y2 y
      ]
  in
    SE.svg
      [ SA.classes [ wrap "hamburger" ]
      , SA.viewBox 0.0 0.0 32.0 32.0
      , HPA.hidden "true"
      ]
      [ line "top" 8.0
      , line "middle" 16.0
      , line "bottom" 24.0
      ]
