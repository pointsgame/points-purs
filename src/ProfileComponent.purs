module ProfileComponent
  ( Availability(..)
  , Input
  , Output(..)
  , profileComponent
  ) where

import Prelude

import Data.Foldable (traverse_)
import Data.Maybe (Maybe(..))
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

-- | What is known about the nickname checked last.
data Availability
  = AvailabilityInit
  | AvailabilityChecking String
  | AvailabilityAvailable String
  | AvailabilityTaken String

derive instance Eq Availability

type Input = { currentNickname :: String, availability :: Availability }

data Output
  = CheckNickname String
  -- | The nickname doesn't need the check started before anymore.
  | ResetCheck
  | ChangeNickname String

profileComponent :: forall query m. MonadAff m => H.Component query Input Output m
profileComponent =
  Hooks.component \{ outputToken } { currentNickname, availability } -> Hooks.do
    nickname /\ nicknameId <- Hooks.useState currentNickname
    -- The check that starts when typing stops.
    _ /\ checkId <- Hooks.useState (Nothing :: Maybe H.ForkId)

    let
      unchanged = nickname == "" || nickname == currentNickname
      isAvailable = not unchanged && availability == AvailabilityAvailable nickname
      status
        | unchanged = { class: "", text: "" }
        | isAvailable = { class: "is-available", text: "Available" }
        | availability == AvailabilityTaken nickname = { class: "is-taken", text: "Already taken" }
        | otherwise = { class: "is-checking", text: "Checking…" }

      handleInput value = do
        Hooks.put nicknameId value
        traverse_ Hooks.kill =<< Hooks.get checkId
        if value == currentNickname || value == "" then do
          Hooks.put checkId Nothing
          Hooks.raise outputToken ResetCheck
        else do
          check <- Hooks.fork do
            liftAff $ Aff.delay $ Milliseconds 500.0
            Hooks.raise outputToken $ CheckNickname value
          Hooks.put checkId $ Just check

    Hooks.pure $ page
      [ card "profile" "Profile"
          [ row "nickname" "Nickname"
              [ HH.input
                  [ HP.id "nickname"
                  , HP.type_ HP.InputText
                  , cls status.class
                  , HP.value nickname
                  , HE.onValueInput handleInput
                  ]
              ]
          , HH.p [ cls $ "nickname-status " <> status.class, HPA.role "status" ] [ HH.text status.text ]
          , HH.div
              [ cls "actions" ]
              [ HH.button
                  [ cls "btn btn-primary"
                  , HP.type_ HP.ButtonButton
                  , HP.disabled $ not isAvailable
                  , HE.onClick $ const $ Hooks.raise outputToken $ ChangeNickname nickname
                  ]
                  [ HH.text "Update profile" ]
              ]
          ]
      ]
