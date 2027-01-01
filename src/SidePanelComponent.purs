module SidePanelComponent
  ( Input
  , Output(..)
  , sidePanelComponent
  ) where

import Prelude

import ConfigMeta (configMeta)
import Data.Array as Array
import Data.Foldable (elem, foldMap)
import Data.Int (round)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Newtype (unwrap, wrap)
import Data.Number.Format (fixed, toStringWith)
import Data.Ord.Down (Down(..))
import Data.Tuple (Tuple(..), snd)
import Data.Tuple.Nested ((/\))
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Elements.Keyed as HK
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.HTML.Properties.ARIA as HPA
import Halogen.Hooks as Hooks
import Html (cls)
import Message as Message
import Player (Player(..))
import PlayerDot (playerDot)
import Render (DrawSettings)
import Translations (Translations)
import UseConfirmation (useConfirmation)
import UsePreview (Hover, usePreview)

data Output
  = WatchGame Message.GameId
  | JoinGame Message.GameId
  | ContinueLocalGame
  | RemoveLocalGame
  -- | The cursor stays on a game.
  | PreviewGame Message.GameId
  | PreviewLocalGame
  -- | The cursor isn't on a game anymore.
  | HidePreview
  | OpenProfile Message.PlayerId

type Input =
  { i18n :: Translations
  , activePlayerId :: Maybe Message.PlayerId
  , games :: Message.Games
  , openGames :: Message.OpenGames
  , players :: Message.Players
  -- | The saved local game.
  , localGame :: Maybe { config :: Message.GameConfig, withAI :: Boolean }
  -- | What is shown now.
  , shownGameId :: Maybe Message.GameId
  , localGameShown :: Boolean
  , shownPlayerId :: Maybe Message.PlayerId
  , drawSettings :: DrawSettings
  }

sidePanelComponent :: forall query m. MonadAff m => H.Component query Input Output m
sidePanelComponent =
  Hooks.component \{ outputToken } input -> Hooks.do
    collapsed /\ collapsedId <- Hooks.useState false
    removal <- useConfirmation
    joining <- useConfirmation
    let
      raise = Hooks.raise outputToken
      { i18n } = input
    previewable <- usePreview raise $ raise HidePreview
    let
      localGame = input.localGame # foldMap \{ config, withAI } ->
        [ confirmableRow
            { kind: "roster-remove"
            , symbol: "×"
            , prompt: i18n.deletePrompt
            , title: i18n.deleteLocalGame
            , confirmTitle: i18n.confirmDeleteLocalGame
            }
            (isJust removal.pending)
            (removal.confirm unit $ raise RemoveLocalGame)
            $ clickableRow input.localGameShown (previewable PreviewLocalGame) [ HH.text $ if withAI then i18n.aiGame else i18n.localGame ] (configMeta config [])
            $ raise ContinueLocalGame
        ]

      games = Map.toUnfoldableUnordered input.games <#> \(Tuple gameId { redPlayer, blackPlayer, config }) ->
        Tuple gameId $ clickableRow (input.shownGameId == Just gameId) (previewable $ PreviewGame gameId)
          [ HH.text $ Message.displayName redPlayer
          , HH.span [ cls "roster-separator" ] [ HH.text i18n.versus ]
          , HH.text $ Message.displayName blackPlayer
          ]
          (configMeta config [])
          (raise $ WatchGame gameId)

      canJoin { playerId, opponentId } = isJust input.activePlayerId
        && not (elem playerId input.activePlayerId)
        && (isNothing opponentId || opponentId == input.activePlayerId)

      -- Only online players are known.
      opponentName opponentId = Message.displayName <$> Map.lookup opponentId input.players

      openGames = Map.toUnfoldableUnordered input.openGames <#> \(Tuple gameId openGame@{ player, config, opponentId, color }) ->
        let
          order = case unwrap color of
            Red -> i18n.playsFirst
            Black -> i18n.playsSecond
          playerName = Message.displayName player
          restriction id = maybe i18n.onlyAnotherPlayerCanJoin i18n.onlyPlayerCanJoin $ opponentName id
          title = order playerName <> foldMap (\id -> "\n" <> restriction id) opponentId
          name =
            [ HH.text playerName ]
              <> foldMap
                ( \id ->
                    [ HH.span [ cls "roster-separator" ] [ HH.text i18n.for ]
                    , HH.text $ fromMaybe i18n.forAnotherPlayer $ opponentName id
                    ]
                )
                opponentId
          meta = configMeta config [ HH.text "|", playerDot input.drawSettings $ unwrap color ]
          row = staticRow title name meta
        in
          if canJoin openGame then
            confirmableRow
              { kind: "roster-play"
              , symbol: "▸"
              , prompt: i18n.playPrompt
              , title: i18n.playWith playerName
              , confirmTitle: i18n.confirmPlayWith playerName
              }
              (joining.pending == Just gameId)
              (joining.confirm gameId $ raise $ JoinGame gameId)
              row
          else row

    Hooks.pure $ HH.aside
      [ cls $ "side-panel" <> if collapsed then " side-panel-collapsed" else "" ]
      [ HH.button
          [ cls "side-panel-toggle"
          , HP.type_ HP.ButtonButton
          , HP.title $ if collapsed then i18n.expand else i18n.collapse
          , HPA.expanded $ show $ not collapsed
          , HE.onClick $ const $ Hooks.modify_ collapsedId not
          ]
          [ HH.text $ if collapsed then "»" else "«" ]
      , HH.div
          [ cls "side-panel-content" ]
          [ section i18n.games $ localGame <>
              -- With the keys the cursor leaves a row when it moves or disappears.
              [ HK.div_ games ]
          , section i18n.openGames openGames
          , section i18n.players $ playerRows i18n input.shownPlayerId input.players (raise <<< OpenProfile)
          ]
      ]

section :: forall w i. String -> Array (HH.HTML w i) -> HH.HTML w i
section title rows = HH.section_ $ [ HH.h2 [ cls "roster-header" ] [ HH.text title ] ] <> rows

clickableRow :: forall w i. Boolean -> Hover i -> Array (HH.HTML w i) -> Array (HH.HTML w i) -> i -> HH.HTML w i
clickableRow current { onEnter, onLeave } name meta action =
  HH.button
    [ cls "roster-row"
    , HP.type_ HP.ButtonButton
    , HP.attr (wrap "aria-current") $ show current
    , HE.onClick $ const action
    , HE.onMouseEnter $ const onEnter
    , HE.onMouseLeave $ const onLeave
    ]
    $ rowContent name meta

staticRow :: forall w i. String -> Array (HH.HTML w i) -> Array (HH.HTML w i) -> HH.HTML w i
staticRow title name meta = HH.div [ cls "roster-row", HP.title title ] $ rowContent name meta

-- | A row followed by a button which has to be pressed twice.
confirmableRow
  :: forall w i
   . { kind :: String, symbol :: String, prompt :: String, title :: String, confirmTitle :: String }
  -> Boolean
  -> i
  -> HH.HTML w i
  -> HH.HTML w i
confirmableRow { kind, symbol, prompt, title, confirmTitle } pending action row =
  HH.div
    [ cls "roster-confirmable" ]
    [ row
    , HH.button
        [ cls $ "roster-action " <> kind <> if pending then " btn-confirm" else ""
        , HP.type_ HP.ButtonButton
        , HP.title currentTitle
        , HPA.label currentTitle
        , HE.onClick $ const action
        ]
        [ HH.text $ if pending then prompt else symbol ]
    ]
  where
  currentTitle = if pending then confirmTitle else title

rowContent :: forall w i. Array (HH.HTML w i) -> Array (HH.HTML w i) -> Array (HH.HTML w i)
rowContent name meta =
  [ HH.span [ cls "roster-name" ] name
  , HH.span [ cls "roster-meta" ] meta
  ]

highVolatilityThreshold :: Number
highVolatilityThreshold = 0.06

-- | Players with an uncertain rating go last.
playerRows :: forall w i. Translations -> Maybe Message.PlayerId -> Message.Players -> (Message.PlayerId -> i) -> Array (HH.HTML w i)
playerRows i18n shownPlayerId players onOpen =
  let
    sorted = Array.sortBy (comparing (Down <<< _.rating <<< snd)) $ Map.toUnfoldableUnordered players
    { yes: uncertain, no: certain } = Array.partition (\(Tuple _ player) -> player.volatility >= highVolatilityThreshold) sorted
    formatNumber digits = toStringWith $ fixed digits
    render element (Tuple playerId player) =
      HH.button
        [ cls "roster-row"
        , HP.type_ HP.ButtonButton
        , HP.title $ i18n.ratingHint
            { rating: formatNumber 2 player.rating
            , deviation: formatNumber 2 player.deviation
            , volatility: formatNumber 5 player.volatility
            }
        , HP.attr (wrap "aria-current") $ show $ shownPlayerId == Just playerId
        , HE.onClick $ const $ onOpen playerId
        ]
        $ rowContent
            [ HH.text $ Message.displayName player ]
            [ element [ HH.text $ show $ round player.rating ] ]
  in
    map (render HH.span_) certain <> map (render HH.i_) uncertain
