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
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..), fst)
import Data.Tuple.Nested ((/\))
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.HTML.Properties.ARIA as HPA
import Halogen.Hooks as Hooks
import Html (card, cls, page, row, segmented)
import Message as Message
import Opening as Opening
import Player (Player(..))
import Player as Player
import Translations (Translations)

type Input =
  { i18n :: Translations
  , activePlayerId :: Maybe Message.PlayerId
  , openGames :: Message.OpenGames
  }

data Output
  -- | An online game where we play for the given side.
  = CreateGame Message.GameConfig Player
  -- | A game on this device. The AI plays for the given side.
  | StartLocalGame Message.GameConfig (Maybe Player)
  | CloseGame Message.GameId

data Opponent = Online | AI | Local

derive instance Eq Opponent

-- | The values as they are typed.
type Form =
  { width :: String
  , height :: String
  , minutes :: String
  , seconds :: String
  , increment :: String
  , control :: Message.TimeControl
  , opening :: Message.Opening
  }

defaultForm :: Form
defaultForm =
  { width: "39"
  , height: "32"
  , minutes: "5"
  , seconds: "0"
  , increment: "5"
  , control: Message.Fischer
  , opening: Message.Cross
  }

fromConfig :: Message.GameConfig -> Form
fromConfig { size, time, opening } =
  { width: show size.width
  , height: show size.height
  , minutes: show $ time.total / 60
  , seconds: show $ time.total `mod` 60
  , increment: show time.increment
  , control: time.control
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

-- | The texts depend on the language, which might change while they are shown.
type Error = Translations -> String

toConfig :: Form -> Either Error Message.GameConfig
toConfig form = do
  width <- inRange _.width ranges.side form.width
  height <- inRange _.height ranges.side form.height
  minutes <- inRange _.minutes ranges.minutes form.minutes
  seconds <- inRange _.seconds ranges.seconds form.seconds
  increment <- inRange (_.name <<< controlTexts form.control) ranges.increment form.increment
  unless (Opening.fits form.opening width height)
    $ Left _.openingDoesNotFit
  pure
    { size: { width, height }
    , time: { total: minutes * 60 + seconds, increment, control: form.control }
    , opening: form.opening
    }
  where
  inRange name { from, to } str = case Int.fromString str of
    Just value | value >= from && value <= to -> Right value
    _ -> Left \i18n ->
      i18n.outOfRange { name: name i18n, from, to }

controlTexts :: Message.TimeControl -> Translations -> { name :: String, description :: String }
controlTexts control i18n = case control of
  Message.Fischer -> { name: i18n.increment, description: i18n.incrementHint }
  Message.Delay -> { name: i18n.delay, description: i18n.delayHint }

-- | Time is only enforced by the server.
longEnough :: Message.GameConfig -> Either Error Message.GameConfig
longEnough config
  | config.time.total < 30 = Left _.timeTooShort
  | otherwise = Right config

openings :: Translations -> Array { value :: String, name :: String, opening :: Message.Opening }
openings i18n =
  [ { value: "Cross", name: i18n.cross, opening: Message.Cross }
  , { value: "TripleCross", name: i18n.tripleCross, opening: Message.TripleCross }
  , { value: "QuadrupleCross", name: i18n.quadrupleCross, opening: Message.QuadrupleCross }
  ]

controls :: Array Message.TimeControl
controls = [ Message.Fischer, Message.Delay ]

createGameComponent :: forall query m. MonadAff m => H.Component query Input Output m
createGameComponent =
  Hooks.component \{ outputToken } { i18n, activePlayerId, openGames } -> Hooks.do
    chosenOpponent /\ opponentId <- Hooks.useState (Nothing :: Maybe Opponent)
    humanPlayer /\ humanPlayerId <- Hooks.useState Red
    ownForm /\ formId <- Hooks.useState defaultForm
    error /\ errorId <- Hooks.useState (Nothing :: Maybe Error)
    let
      signedIn = isJust activePlayerId
      -- Playing online isn't possible right away without signing in.
      opponent = fromMaybe (if signedIn then Online else AI) chosenOpponent

      -- While our game waits for an opponent its parameters are shown.
      waitingGame =
        if opponent /= Online then Nothing
        else activePlayerId >>= \playerId ->
          Array.find (\(Tuple _ openGame) -> openGame.playerId == playerId) (Map.toUnfoldable openGames)

      form = case waitingGame of
        Just (Tuple _ openGame) -> fromConfig openGame.config
        Nothing -> ownForm
      player = case waitingGame of
        Just (Tuple _ openGame) -> unwrap openGame.color
        Nothing -> humanPlayer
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

      button classes isDisabled text onClick =
        HH.button
          [ cls $ "btn " <> classes
          , HP.type_ HP.ButtonButton
          , HP.disabled isDisabled
          , HE.onClick $ const onClick
          ]
          [ HH.text text ]

      action = case opponent, waitingGame of
        Online, Just waiting -> button "" false i18n.cancelGame $ Hooks.raise outputToken $ CloseGame $ fst waiting
        Online, Nothing -> button "btn-primary" (not signedIn) i18n.createGame $ submit (\config -> CreateGame config humanPlayer) $ toConfig form >>= longEnough
        AI, _ -> button "btn-primary" false i18n.startGame
          $ submit (\config -> StartLocalGame config $ Just $ Player.nextPlayer humanPlayer)
          $ toConfig form
        Local, _ -> button "btn-primary" false i18n.startGame $ submit (\config -> StartLocalGame config Nothing) $ toConfig form

    Hooks.pure $ page
      [ card "create-game" (if disabled then i18n.waitingForOpponent else i18n.newGame) $
          [ segmented "opponent" i18n.opponent false
              [ { value: Online, text: i18n.online }
              , { value: AI, text: i18n.againstAI }
              , { value: Local, text: i18n.onOneDevice }
              ]
              opponent
              \value -> Hooks.put opponentId (Just value) *> Hooks.put errorId Nothing
          , row "width" i18n.board
              [ number "width" i18n.width ranges.side form.width \val -> _ { width = val }
              , unit' "×"
              , number "height" i18n.height ranges.side form.height \val -> _ { height = val }
              ]
          , row "opening" i18n.opening
              [ HH.select
                  [ HP.id "opening"
                  , HP.disabled disabled
                  , HE.onValueChange \val ->
                      for_ (Array.find (\{ value } -> value == val) $ openings i18n) \{ opening } ->
                        Hooks.modify_ formId _ { opening = opening }
                  ]
                  $ openings i18n <#> \{ value, name, opening } ->
                      HH.option [ HP.value value, HP.selected $ opening == form.opening ] [ HH.text name ]
              ]
          , row "minutes" i18n.time
              [ number "minutes" i18n.minutes ranges.minutes form.minutes \val -> _ { minutes = val }
              , unit' i18n.minutesUnit
              , number "seconds" i18n.seconds ranges.seconds form.seconds \val -> _ { seconds = val }
              , unit' i18n.secondsUnit
              ]
          , row "increment" i18n.perMove
              [ HH.select
                  [ HP.id "time-control"
                  , HPA.label i18n.timeControl
                  , HP.title $ _.description $ controlTexts form.control i18n
                  , HP.disabled disabled
                  , HE.onSelectedIndexChange \index ->
                      for_ (Array.index controls index) \control -> Hooks.modify_ formId _ { control = control }
                  ]
                  $ controls <#> \control ->
                      HH.option [ HP.selected $ control == form.control ] [ HH.text $ _.name $ controlTexts control i18n ]
              , number "increment" (_.name $ controlTexts form.control i18n) ranges.increment form.increment \val -> _ { increment = val }
              , unit' i18n.secondsUnit
              ]
          ]
            <>
              ( if opponent == Local then []
                else
                  [ HH.div
                      [ cls "row" ]
                      [ HH.span_ [ HH.text i18n.youPlay ]
                      , segmented "human-player" i18n.youPlay disabled
                          [ { value: Red, text: i18n.first }
                          , { value: Black, text: i18n.second }
                          ]
                          player
                          $ Hooks.put humanPlayerId
                      ]
                  ]
              )
            <>
              [ HH.div [ cls "actions" ] [ action ]
              , if opponent == Online && not signedIn then HH.p [ cls "form-hint" ] [ HH.text i18n.signInToPlay ]
                else HH.text ""
              , case error of
                  Just message | not disabled -> HH.p [ cls "form-error", HPA.role "alert" ] [ HH.text $ message i18n ]
                  _ -> HH.text ""
              ]
      ]
