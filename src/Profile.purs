-- | The page of a player with the games they have played.
module Profile
  ( Profile
  , Loading(..)
  , Output(..)
  , hasGame
  , init
  , profilePage
  , receive
  ) where

import Prelude

import ConfigMeta (configMeta)
import Data.Array as Array
import Data.DateTime.Instant as Instant
import Data.Foldable (any)
import Data.Int (round)
import Data.Maybe (Maybe(..))
import Data.Newtype (unwrap)
import Data.Tuple (Tuple(..))
import Halogen.HTML as HH
import Halogen.HTML.Elements.Keyed as HK
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.HTML.Properties.ARIA as HPA
import Html (card, cls, page)
import Message as Message
import Player (Player(..))
import PlayerDot (playerDot)
import Render (DrawSettings)
import Translations (Translations)
import UsePreview (Hover)

foreign import formatDateTime :: String -> Number -> String

data Loading
  -- | There was no connection to request the page.
  = NotRequested
  | Requested
  | Received
  -- | The connection was lost before the answer. It might be because of the
  -- | request itself, so it must not be repeated automatically.
  | Failed

derive instance Eq Loading

type Profile =
  { playerId :: Message.PlayerId
  -- | The page of the games to show, starting from 0.
  , page :: Int
  , loading :: Loading
  -- | What was received the last time, which might be another page.
  , content :: Maybe Message.Profile
  }

data Output
  = OpenPage Int
  | OpenGame Message.GameId
  | Retry

init :: Message.PlayerId -> Int -> Profile
init playerId number = { playerId, page: number, loading: NotRequested, content: Nothing }

-- | Ignores everything but the page which is waited for.
receive :: Message.Profile -> Profile -> Profile
receive content profile
  | content.playerId == profile.playerId && content.page == profile.page = profile { loading = Received, content = Just content }
  | otherwise = profile

-- | Whether the game is in the shown list.
hasGame :: Message.GameId -> Profile -> Boolean
hasGame gameId profile = any (any (eq gameId <<< _.gameId) <<< _.games) profile.content

profilePage :: forall w i. Translations -> DrawSettings -> Profile -> (Message.GameId -> Hover i) -> (Output -> i) -> HH.HTML w i
profilePage i18n drawSettings profile previewable onOutput = page
  [ case profile.content of
      Nothing -> card "profile" i18n.player status
      Just { player: Nothing } -> card "profile" i18n.player [ hint i18n.noSuchPlayer ]
      Just content@{ player: Just player } -> card "profile" (Message.displayName player) $
        [ HH.p
            [ cls "profile-summary" ]
            [ HH.text $ i18n.ratingSummary { rating: round player.rating, deviation: round player.deviation }
                <> " · "
                <> i18n.gamesCount content.gamesCount
            ]
        ]
          <> gamesList content
          <> (if profile.loading == Failed then status else [])
          <> pager content
  ]
  where
  hint text = HH.p [ cls "form-hint" ] [ HH.text text ]

  status = case profile.loading of
    Failed ->
      [ HH.p [ cls "form-error" ] [ HH.text i18n.gamesNotLoaded ]
      , HH.div
          [ cls "actions" ]
          [ HH.button
              [ cls "btn", HP.type_ HP.ButtonButton, HE.onClick $ const $ onOutput Retry ]
              [ HH.text i18n.tryAgain ]
          ]
      ]
    _ -> [ hint i18n.loading ]

  gamesList { games }
    | Array.null games = [ hint i18n.noFinishedGames ]
    | otherwise =
        -- With the keys the cursor leaves a row when it moves.
        [ HK.div
            -- The previous page stays until the next one is received.
            [ cls "profile-games", HPA.busy $ show $ profile.loading == Requested ]
            $ map gameRow games
        ]

  gameRow { gameId, game, startTime, result } =
    let
      color = if game.redPlayerId == profile.playerId then Red else Black
      outcome = resultText i18n color result
      { onEnter, onLeave } = previewable gameId
    in
      Tuple gameId $ HH.button
        [ cls "profile-game"
        , HP.type_ HP.ButtonButton
        , HE.onClick $ const $ onOutput $ OpenGame gameId
        , HE.onMouseEnter $ const onEnter
        , HE.onMouseLeave $ const onLeave
        ]
        [ HH.span
            [ cls "profile-result" ]
            [ HH.strong [ cls outcome.class ] [ HH.text outcome.text ], HH.text $ " " <> outcome.reason ]
        , HH.span
            [ cls "profile-players" ]
            [ HH.span [ cls "profile-player" ] [ playerDot drawSettings Red, HH.text $ Message.displayName game.redPlayer ]
            , HH.span [ cls "profile-player" ] [ playerDot drawSettings Black, HH.text $ Message.displayName game.blackPlayer ]
            ]
        , HH.span [ cls "roster-meta" ] $ configMeta game.config []
        , HH.span
            [ cls "profile-date" ]
            [ HH.text $ formatDateTime i18n.locale $ unwrap $ Instant.unInstant $ unwrap startTime ]
        ]

  pager { pagesCount } =
    let
      -- The page might be after the last one when it comes from the address.
      last = max 0 $ pagesCount - 1

      button target icon label =
        HH.button
          [ cls "btn btn-small history-button"
          , HP.type_ HP.ButtonButton
          , HP.title label
          , HPA.label label
          , HPA.disabled $ show $ target == profile.page
          , HE.onClick $ const $ onOutput $ OpenPage target
          ]
          [ HH.text icon ]
    in
      if last == 0 && profile.page == 0 then []
      else
        [ HH.nav
            [ cls "profile-pager", HPA.label i18n.pages ]
            [ button 0 "«" i18n.latestGames
            , button (min last $ max 0 $ profile.page - 1) "‹" i18n.laterGames
            , HH.span [ cls "history-count" ] [ HH.text $ show (profile.page + 1) <> " / " <> show (last + 1) ]
            , button (min last $ profile.page + 1) "›" i18n.earlierGames
            , button last "»" i18n.earliestGames
            ]
        ]

-- | The result from the point of view of the player with the given color.
resultText :: Translations -> Player -> Message.GameResult -> { class :: String, text :: String, reason :: String }
resultText i18n color result = case result of
  Message.WinGameResult winner reason ->
    let
      outcome = if unwrap winner == color then { class: "is-won", text: i18n.won } else { class: "is-lost", text: i18n.lost }
    in
      { class: outcome.class
      , text: outcome.text
      , reason: case reason of
          Message.ResignedWinReason -> i18n.byResignation
          Message.GroundedWinReason -> i18n.byGrounding
          Message.TimeOutWinReason -> i18n.onTime
      }
  Message.DrawGameResult reason ->
    { class: "is-draw"
    , text: i18n.drawn
    , reason: case reason of
        Message.AgreementDrawReason -> i18n.byAgreement
        Message.GroundedDrawReason -> i18n.byGrounding
    }
