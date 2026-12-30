module SidePanelComponent
  ( Input
  , Output(..)
  , sidePanelComponent
  ) where

import Prelude

import Data.Array as Array
import Data.Foldable (elem, foldMap, traverse_)
import Data.Int (round)
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust, isNothing, maybe)
import Data.Newtype (unwrap, wrap)
import Data.Number.Format (fixed, toStringWith)
import Data.Ord.Down (Down(..))
import Data.Time.Duration (Milliseconds(..))
import Data.Tuple (Tuple(..), snd)
import Data.Tuple.Nested ((/\))
import Effect.Aff as Aff
import Effect.Aff.Class (class MonadAff, liftAff)
import Effect.Class (liftEffect)
import Effect.Ref as Ref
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
import UseConfirmation (useConfirmation)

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

type Input =
  { activePlayerId :: Maybe Message.PlayerId
  , games :: Message.Games
  , openGames :: Message.OpenGames
  , players :: Message.Players
  -- | The saved local game.
  , localGame :: Maybe { config :: Message.GameConfig, withAI :: Boolean }
  -- | What is shown now.
  , shownGameId :: Maybe Message.GameId
  , localGameShown :: Boolean
  , drawSettings :: DrawSettings
  }

-- | How long the cursor has to stay on a game to preview it, so nothing is
-- | requested for the games it only passes by.
previewDelay :: Milliseconds
previewDelay = Milliseconds 150.0

sidePanelComponent :: forall query m. MonadAff m => H.Component query Input Output m
sidePanelComponent =
  Hooks.component \{ outputToken } input -> Hooks.do
    collapsed /\ collapsedId <- Hooks.useState false
    removal <- useConfirmation
    joining <- useConfirmation
    _ /\ previewTimerRef <- Hooks.useRef Nothing
    let
      raise = Hooks.raise outputToken

      hidePreview = do
        traverse_ Hooks.kill =<< liftEffect (Ref.read previewTimerRef)
        raise HidePreview

      previewable preview =
        { onEnter: do
            hidePreview
            timer <- Hooks.fork do
              liftAff $ Aff.delay previewDelay
              raise preview
            liftEffect $ Ref.write (Just timer) previewTimerRef
        , onLeave: hidePreview
        }

      localGame = input.localGame # foldMap \{ config, withAI } ->
        [ confirmableRow
            { kind: "roster-remove"
            , symbol: "×"
            , prompt: "Delete?"
            , title: "Delete the local game"
            , confirmTitle: "Click again to delete the local game"
            }
            (isJust removal.pending)
            (removal.confirm unit $ raise RemoveLocalGame)
            $ clickableRow input.localGameShown (previewable PreviewLocalGame) [ HH.text $ if withAI then "AI game" else "Local game" ] (configMeta config [])
            $ raise ContinueLocalGame
        ]

      games = Map.toUnfoldableUnordered input.games <#> \(Tuple gameId { redPlayer, blackPlayer, config }) ->
        Tuple gameId $ clickableRow (input.shownGameId == Just gameId) (previewable $ PreviewGame gameId)
          [ HH.text $ Message.displayName redPlayer
          , HH.span [ cls "roster-separator" ] [ HH.text "vs" ]
          , HH.text $ Message.displayName blackPlayer
          ]
          (configMeta config [])
          (raise $ WatchGame gameId)

      canJoin { playerId, opponentId } = isJust input.activePlayerId
        && not (elem playerId input.activePlayerId)
        && (isNothing opponentId || opponentId == input.activePlayerId)

      -- Only online players are known.
      opponentName opponentId = maybe "another player" Message.displayName $ Map.lookup opponentId input.players

      openGames = Map.toUnfoldableUnordered input.openGames <#> \(Tuple gameId openGame@{ player, config, opponentId, color }) ->
        let
          order = case unwrap color of
            Red -> "plays first"
            Black -> "plays second"
          title = Message.displayName player <> " " <> order <> foldMap (\id -> "\nOnly " <> opponentName id <> " can join") opponentId
          name =
            [ HH.text $ Message.displayName player ]
              <> foldMap
                ( \id ->
                    [ HH.span [ cls "roster-separator" ] [ HH.text "for" ]
                    , HH.text $ opponentName id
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
              , prompt: "Play?"
              , title: "Play with " <> Message.displayName player
              , confirmTitle: "Click again to play with " <> Message.displayName player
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
          , HP.title $ if collapsed then "Expand" else "Collapse"
          , HPA.expanded $ show $ not collapsed
          , HE.onClick $ const $ Hooks.modify_ collapsedId not
          ]
          [ HH.text $ if collapsed then "»" else "«" ]
      , HH.div
          [ cls "side-panel-content" ]
          [ section "Games" $ localGame <>
              -- With the keys the cursor leaves a row when it moves or disappears.
              [ HK.div_ games ]
          , section "Open games" openGames
          , section "Players" $ playerRows input.players
          ]
      ]

section :: forall w i. String -> Array (HH.HTML w i) -> HH.HTML w i
section title rows = HH.section_ $ [ HH.h2 [ cls "roster-header" ] [ HH.text title ] ] <> rows

clickableRow :: forall w i. Boolean -> { onEnter :: i, onLeave :: i } -> Array (HH.HTML w i) -> Array (HH.HTML w i) -> i -> HH.HTML w i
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
playerRows :: forall w i. Message.Players -> Array (HH.HTML w i)
playerRows players =
  let
    sorted = Array.sortBy (comparing (Down <<< _.rating)) $ map snd (Map.toUnfoldableUnordered players :: Array _)
    { yes: uncertain, no: certain } = Array.partition (\player -> player.volatility >= highVolatilityThreshold) sorted
    format digits = toStringWith $ fixed digits
    render element player = staticRow
      ( "Rating: " <> format 2 player.rating
          <> "\nDeviation: "
          <> format 2 player.deviation
          <> "\nVolatility: "
          <> format 5 player.volatility
      )
      [ HH.text $ Message.displayName player ]
      [ element [ HH.text $ show $ round player.rating ] ]
  in
    map (render HH.span_) certain <> map (render HH.i_) uncertain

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
