-- | Asks a player to choose a nickname.
module NicknameComponent
  ( Availability(..)
  , Input
  , Output(..)
  , checkedNickname
  , nicknameComponent
  ) where

import Prelude

import Data.Foldable (traverse_)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.Regex as Regex
import Data.String.Regex.Flags (unicode)
import Data.String.Regex.Unsafe (unsafeRegex)
import Data.Time.Duration (Milliseconds(..))
import Data.Tuple.Nested ((/\))
import Effect.Aff as Aff
import Effect.Aff.Class (class MonadAff, liftAff)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.HTML.Properties.ARIA as HPA
import Halogen.Hooks as Hooks
import Html (card, cls, page, row)
import Translations (Translations)
import Web.UIEvent.KeyboardEvent as KeyboardEvent

-- | What is known about the nickname checked last.
data Availability
  = AvailabilityInit
  | AvailabilityChecking String
  | AvailabilityAvailable String
  | AvailabilityTaken String

derive instance Eq Availability

checkedNickname :: Availability -> Maybe String
checkedNickname = case _ of
  AvailabilityInit -> Nothing
  AvailabilityChecking nickname -> Just nickname
  AvailabilityAvailable nickname -> Just nickname
  AvailabilityTaken nickname -> Just nickname

type Input =
  { i18n :: Translations
  , suggestion :: Maybe String
  , availability :: Availability
  , connected :: Boolean
  -- | Whether the player may refuse to choose.
  , canCancel :: Boolean
  }

data Output
  = CheckNickname String
  -- | The nickname doesn't need the check started before anymore.
  | ResetCheck
  | ChooseNickname String
  | Cancel

-- | The server has the same rules.
isValid :: String -> Boolean
isValid = Regex.test $ unsafeRegex "^[\\p{Alphabetic}\\p{N}_]{3,32}$" unicode

nicknameComponent :: forall query m. MonadAff m => H.Component query Input Output m
nicknameComponent =
  Hooks.component \{ outputToken } { i18n, suggestion, availability, connected, canCancel } -> Hooks.do
    nickname /\ nicknameId <- Hooks.useState $ fromMaybe "" suggestion
    -- The check that starts when typing stops.
    _ /\ checkId <- Hooks.useState (Nothing :: Maybe H.ForkId)

    Hooks.useLifecycleEffect do
      when (isValid nickname) $ Hooks.raise outputToken $ CheckNickname nickname
      pure Nothing

    let
      isAvailable = availability == AvailabilityAvailable nickname
      canChoose = connected && isAvailable
      status
        | nickname == "" = { class: "", text: "" }
        | not isValid nickname = { class: "is-taken", text: i18n.nicknameRules }
        | isAvailable = { class: "is-available", text: i18n.nicknameAvailable }
        | availability == AvailabilityTaken nickname = { class: "is-taken", text: i18n.nicknameTaken }
        | otherwise = { class: "is-checking", text: i18n.nicknameChecking }

      handleInput value = do
        Hooks.put nicknameId value
        traverse_ Hooks.kill =<< Hooks.get checkId
        if isValid value then do
          check <- Hooks.fork do
            liftAff $ Aff.delay $ Milliseconds 500.0
            Hooks.raise outputToken $ CheckNickname value
          Hooks.put checkId $ Just check
        else do
          Hooks.put checkId Nothing
          Hooks.raise outputToken ResetCheck

      choose = when canChoose $ Hooks.raise outputToken $ ChooseNickname nickname

    Hooks.pure $ page
      [ card "choose-nickname" i18n.chooseNickname $
          [ row "nickname" i18n.nickname
              [ HH.input
                  [ HP.id "nickname"
                  , HP.type_ HP.InputText
                  , HP.autocomplete HP.AutocompleteOff
                  , HP.autofocus true
                  , cls status.class
                  , HP.value nickname
                  , HE.onValueInput handleInput
                  , HE.onKeyDown \e -> when (KeyboardEvent.key e == "Enter") choose
                  ]
              ]
          , HH.p [ cls $ "nickname-status " <> status.class, HPA.role "status" ] [ HH.text status.text ]
          , HH.p [ cls "form-hint" ] [ HH.text i18n.nicknameHint ]
          , HH.div
              [ cls "actions" ]
              $
                ( if canCancel then
                    [ HH.button
                        [ cls "btn"
                        , HP.type_ HP.ButtonButton
                        , HE.onClick $ const $ Hooks.raise outputToken Cancel
                        ]
                        [ HH.text i18n.cancel ]
                    ]
                  else []
                )
                  <>
                    [ HH.button
                        [ cls "btn btn-primary"
                        , HP.type_ HP.ButtonButton
                        , HP.disabled $ not canChoose
                        , HE.onClick $ const choose
                        ]
                        [ HH.text i18n.continue ]
                    ]
          ]
      ]
