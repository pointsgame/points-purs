module CreateGameComponent
  ( Input
  , Output(..)
  , createGameComponent
  ) where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Int as Int
import Data.Map as Map
import Data.Maybe (Maybe(..), isNothing)
import Data.Tuple (Tuple(..), fst)
import Data.Tuple.Nested ((/\))
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.HTML.Properties.ARIA as HPA
import Halogen.Hooks as Hooks
import Html (card, cls, page, row)
import Message as Message
import Opening as Opening

type Input =
  { activePlayerId :: Maybe Message.PlayerId
  , openGames :: Message.OpenGames
  }

data Output
  = CreateGame Message.GameConfig
  | CreateLocalGame Message.GameConfig
  | CloseGame Message.GameId

-- | The values as they are typed.
type Form =
  { width :: String
  , height :: String
  , minutes :: String
  , seconds :: String
  , increment :: String
  , opening :: Message.Opening
  }

defaultForm :: Form
defaultForm = { width: "39", height: "32", minutes: "5", seconds: "0", increment: "5", opening: Message.Cross }

fromConfig :: Message.GameConfig -> Form
fromConfig { size, time, opening } =
  { width: show size.width
  , height: show size.height
  , minutes: show $ time.total / 60
  , seconds: show $ time.total `mod` 60
  , increment: show time.increment
  , opening
  }

type Range = { from :: Int, to :: Int }

ranges :: { side :: Range, minutes :: Range, seconds :: Range, increment :: Range }
ranges =
  { side: { from: 10, to: 50 }
  , minutes: { from: 0, to: 239 }
  , seconds: { from: 0, to: 59 }
  , increment: { from: 0, to: 60 }
  }

toConfig :: Form -> Either String Message.GameConfig
toConfig form = do
  width <- inRange "Width" ranges.side form.width
  height <- inRange "Height" ranges.side form.height
  minutes <- inRange "Minutes" ranges.minutes form.minutes
  seconds <- inRange "Seconds" ranges.seconds form.seconds
  increment <- inRange "Increment" ranges.increment form.increment
  unless (Opening.fits form.opening width height)
    $ Left "This opening needs a board of at least 18x18 with sides differing at most twice"
  pure { size: { width, height }, time: { total: minutes * 60 + seconds, increment }, opening: form.opening }
  where
  inRange name { from, to } str = case Int.fromString str of
    Just value | value >= from && value <= to -> Right value
    _ -> Left $ name <> " must be from " <> show from <> " to " <> show to

-- | Time is only enforced by the server.
longEnough :: Message.GameConfig -> Either String Message.GameConfig
longEnough config
  | config.time.total < 30 = Left "The total time must be at least 30 seconds"
  | otherwise = Right config

openings :: Array { value :: String, name :: String, opening :: Message.Opening }
openings =
  [ { value: "Cross", name: "Cross", opening: Message.Cross }
  , { value: "TripleCross", name: "Triple cross", opening: Message.TripleCross }
  , { value: "QuadrupleCross", name: "Quadruple cross", opening: Message.QuadrupleCross }
  ]

createGameComponent :: forall query m. MonadAff m => H.Component query Input Output m
createGameComponent =
  Hooks.component \{ outputToken } { activePlayerId, openGames } -> Hooks.do
    ownForm /\ formId <- Hooks.useState defaultForm
    error /\ errorId <- Hooks.useState (Nothing :: Maybe String)
    let
      -- While our game waits for an opponent its parameters are shown.
      waitingGame = activePlayerId >>= \playerId ->
        Array.find (\(Tuple _ openGame) -> openGame.playerId == playerId) (Map.toUnfoldable openGames)

      form = case waitingGame of
        Just (Tuple _ openGame) -> fromConfig openGame.config
        Nothing -> ownForm
      disabled = not $ isNothing waitingGame

      submit output = case _ of
        Left message -> Hooks.put errorId $ Just message
        Right config -> do
          Hooks.put errorId Nothing
          Hooks.raise outputToken $ output config

      number id label range value update =
        HH.input
          [ HP.id id
          , HPA.label label
          , HP.title label
          , HP.type_ HP.InputNumber
          , HP.value value
          , HP.min $ Int.toNumber range.from
          , HP.max $ Int.toNumber range.to
          , HP.disabled disabled
          , HE.onValueInput \val -> Hooks.modify_ formId $ update val
          ]

      unit' text = HH.span [ cls "row-unit" ] [ HH.text text ]

      actions = case waitingGame of
        Nothing ->
          [ HH.button
              [ cls "btn btn-primary"
              , HP.type_ HP.ButtonButton
              , HP.disabled $ isNothing activePlayerId
              , HP.title $ if isNothing activePlayerId then "You must be signed in to create a game" else ""
              , HE.onClick $ const $ submit CreateGame $ toConfig form >>= longEnough
              ]
              [ HH.text "Create game" ]
          , HH.button
              [ cls "btn"
              , HP.type_ HP.ButtonButton
              , HE.onClick $ const $ submit CreateLocalGame $ toConfig form
              ]
              [ HH.text "Local game" ]
          ]
        Just waiting ->
          [ HH.button
              [ cls "btn"
              , HP.type_ HP.ButtonButton
              , HE.onClick $ const $ Hooks.raise outputToken $ CloseGame $ fst waiting
              ]
              [ HH.text "Cancel game" ]
          ]

    Hooks.pure $ page
      [ card "create-game" (if disabled then "Waiting for an opponent…" else "New game")
          [ row "width" "Board"
              [ number "width" "Width" ranges.side form.width \val -> _ { width = val }
              , unit' "×"
              , number "height" "Height" ranges.side form.height \val -> _ { height = val }
              ]
          , row "opening" "Opening"
              [ HH.select
                  [ HP.id "opening"
                  , HP.disabled disabled
                  , HE.onValueChange \val ->
                      for_ (Array.find (\{ value } -> value == val) openings) \{ opening } ->
                        Hooks.modify_ formId _ { opening = opening }
                  ]
                  $ openings <#> \{ value, name, opening } ->
                      HH.option [ HP.value value, HP.selected $ opening == form.opening ] [ HH.text name ]
              ]
          , row "minutes" "Time"
              [ number "minutes" "Minutes" ranges.minutes form.minutes \val -> _ { minutes = val }
              , unit' "min"
              , number "seconds" "Seconds" ranges.seconds form.seconds \val -> _ { seconds = val }
              , unit' "s"
              ]
          , row "increment" "Increment"
              [ number "increment" "Increment" ranges.increment form.increment \val -> _ { increment = val }
              , unit' "s per move"
              ]
          , HH.div [ cls "actions" ] actions
          , case error of
              Just message | not disabled -> HH.p [ cls "form-error", HPA.role "alert" ] [ HH.text message ]
              _ -> HH.text ""
          ]
      ]
