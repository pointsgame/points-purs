module AppComponent
  ( Input
  , Query(..)
  , appComponent
  ) where

import Prelude

import BoardColors (defaultDarkColors, withColors)
import Clocks as Clocks
import CreateGameComponent as CreateGame
import Data.Array as Array
import Data.DateTime.Instant as Instant
import Data.Foldable (foldMap, for_, traverse_)
import Data.List.NonEmpty (NonEmptyList)
import Data.List.NonEmpty as NonEmptyList
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Newtype (unwrap, wrap)
import Data.Tuple (Tuple(..))
import Data.Tuple.Nested ((/\))
import DrawSettingsComponent as DrawSettings
import Effect (Effect)
import Effect.Aff.Class (class MonadAff)
import Effect.Class (liftEffect)
import Effect.Now as Now
import Field (Field)
import Field as Field
import FieldComponent (Output(..), fieldComponent)
import GameHeader (gameHeader)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.HTML.Properties.ARIA as HPA
import Halogen.Hooks as Hooks
import Halogen.Subscription as HS
import History as History
import HistoryBar (historyBar)
import Html (cls)
import Language (Language)
import Language as Language
import LocalGame (LocalGame, PersistentLocalGame)
import LocalGame as LocalGame
import MenuComponent as Menu
import Message as Message
import NicknameComponent (Availability(..))
import NicknameComponent as Nickname
import OnlineGame (OnlineGame)
import OnlineGame as OnlineGame
import Opening as Opening
import Player (Player(..))
import Profile (Profile)
import Profile as Profile
import Render (DrawSettings, defaultDrawSettings)
import Route (Route)
import Route as Route
import Sgf as Sgf
import SidePanelComponent as SidePanel
import Translations (Translations)
import Type.Proxy (Proxy(..))
import UseAI (useAI)
import UseConfirmation (useConfirmation)
import UseDarkTheme (useDarkTheme)
import UsePreview (usePreview)
import UsePersistentState as UsePersistentState
import Web.Event.Event as Event
import Web.Event.EventTarget as EET
import Web.HTML as HTML
import Web.HTML.HTMLInputElement as HTMLInputElement
import Web.HTML.Location as Location
import Web.HTML.Window as Window
import Web.Storage.Storage (removeItem, setItem)
import Web.UIEvent.KeyboardEvent as KeyboardEvent

foreign import setCookie :: String -> Effect Unit
foreign import saveFile :: String -> String -> Effect Unit
foreign import playMoveSound :: Effect Unit

data Query a
  = ReceiveMessage Message.Response a
  | Disconnected a
  | OpenRoute Route a

type Input =
  { playerId :: Maybe Message.PlayerId
  , players :: Message.Players
  , openGames :: Message.OpenGames
  , games :: Message.Games
  , watchingGameId :: Maybe Message.GameId
  }

-- | What is shown in the main area.
data Screen
  = HomeScreen
  | OnlineGameScreen OnlineGame
  | LocalGameScreen LocalGame
  | DrawSettingsScreen
  | ProfileScreen Profile

-- | The nickname the player is asked for.
type NicknamePrompt =
  -- | Not signed in until the nickname is chosen if it's set.
  { registration :: Maybe String
  , suggestion :: Maybe String
  , availability :: Availability
  }

screenFields :: Screen -> Maybe (NonEmptyList Field)
screenFields = case _ of
  OnlineGameScreen game -> Just game.fields
  LocalGameScreen game -> Just game.fields
  _ -> Nothing

-- | A game shown while the cursor is on it in the side panel.
data Preview
  -- | We are subscribed to the game as long as it's here. There is no position
  -- | until the server sends it.
  = OnlinePreview Message.GameId (Maybe (NonEmptyList Field))
  | LocalPreview (NonEmptyList Field)

previewFields :: Preview -> Maybe (NonEmptyList Field)
previewFields = case _ of
  OnlinePreview _ fields -> fields
  LocalPreview fields -> Just fields

isPreviewOf :: Message.GameId -> Preview -> Boolean
isPreviewOf gameId = case _ of
  OnlinePreview gameId' _ -> gameId' == gameId
  LocalPreview _ -> false

-- | Whether the game is in the list of the shown profile.
isInProfile :: Message.GameId -> Screen -> Boolean
isInProfile gameId = case _ of
  ProfileScreen profile -> Profile.hasGame gameId profile
  _ -> false

-- | A preview is too small for thick lines and readable coordinates.
previewDrawSettings :: DrawSettings -> DrawSettings
previewDrawSettings = _
  { gridThickness = 1
  , coordsTop = false
  , coordsRight = false
  , coordsBottom = false
  , coordsLeft = false
  }

-- | Changes the online game with the given id if it's shown.
modifyOnlineGame :: Message.GameId -> (OnlineGame -> OnlineGame) -> Screen -> Screen
modifyOnlineGame gameId f = case _ of
  OnlineGameScreen game | game.gameId == gameId -> OnlineGameScreen $ f game
  other -> other

-- | Who can play a local game.
aiPlayers :: Translations -> Array { player :: Maybe Player, text :: String }
aiPlayers i18n =
  [ { player: Nothing, text: i18n.twoPlayers }
  , { player: Just Red, text: i18n.aiPlaysFirst }
  , { player: Just Black, text: i18n.aiPlaysSecond }
  ]

-- | The name of a side in a local game where the AI might play for one of them.
localPlayerName :: Translations -> Maybe Player -> Player -> String
localPlayerName i18n aiPlayer player = case aiPlayer of
  Just player' | player' == player -> "🤖 " <> i18n.ai
  Just _ -> i18n.you
  Nothing -> if player == Red then i18n.player1 else i18n.player2

drawSettingsKey :: String
drawSettingsKey = "draw-settings"

darkColorsKey :: String
darkColorsKey = "dark-colors"

soundKey :: String
soundKey = "sound"

languageKey :: String
languageKey = "language"

localGameKey :: String
localGameKey = "local-game"

_menu :: Proxy "menu"
_menu = Proxy

_sidePanel :: Proxy "sidePanel"
_sidePanel = Proxy

_field :: Proxy "field"
_field = Proxy

_preview :: Proxy "preview"
_preview = Proxy

_createGame :: Proxy "createGame"
_createGame = Proxy

_drawSettings :: Proxy "drawSettings"
_drawSettings = Proxy

_nickname :: Proxy "nickname"
_nickname = Proxy

-- | The given language is used until another one is chosen.
appComponent :: forall m. MonadAff m => Language -> H.Component Query Input Message.Request m
appComponent defaultLanguage =
  Hooks.component \{ queryToken, outputToken } input -> Hooks.do
    activePlayerId /\ activePlayerIdId <- Hooks.useState input.playerId
    openGames /\ openGamesId <- Hooks.useState input.openGames
    games /\ gamesId <- Hooks.useState input.games
    players /\ playersId <- Hooks.useState input.players
    watchingGameId /\ watchingGameIdId <- Hooks.useState input.watchingGameId
    savedDrawSettings /\ drawSettingsId <- UsePersistentState.usePersistentState drawSettingsKey defaultDrawSettings
    darkColors /\ darkColorsId <- UsePersistentState.usePersistentState darkColorsKey defaultDarkColors
    sound /\ soundId <- UsePersistentState.usePersistentState soundKey true
    chosenLanguage /\ chosenLanguageId <- UsePersistentState.usePersistentState languageKey (Nothing :: Maybe Language)
    dark <- useDarkTheme
    savedLocalGame /\ savedLocalGameId <- UsePersistentState.usePersistentState localGameKey (Nothing :: Maybe PersistentLocalGame)
    screen /\ screenId <- Hooks.useState HomeScreen
    connected /\ connectedId <- Hooks.useState true
    nicknamePrompt /\ nicknamePromptId <- Hooks.useState (Nothing :: Maybe NicknamePrompt)
    -- Signing in again is needed because choosing a nickname took too long.
    registrationExpired /\ registrationExpiredId <- Hooks.useState false
    -- The game where resigning is waiting for a confirmation.
    resignation <- useConfirmation
    preview /\ previewId <- Hooks.useState (Nothing :: Maybe Preview)

    let
      language = fromMaybe defaultLanguage chosenLanguage
      i18n = Language.translations language

    Hooks.captures { language } Hooks.useTickEffect do
      liftEffect $ Language.setDocumentLanguage language
      pure Nothing

    let
      moveSound = do
        enabled <- Hooks.get soundId
        when enabled $ liftEffect playMoveSound

      -- Shows the local game and saves it so it can be restored later.
      putLocalGame game = do
        Hooks.put screenId $ LocalGameScreen game
        UsePersistentState.put localGameKey savedLocalGameId $ Just $ LocalGame.toPersistent game

      -- Changes the local game if it's shown and the change is possible.
      updateLocalGame change = do
        now <- liftEffect Now.now
        currentScreen <- Hooks.get screenId
        case currentScreen of
          LocalGameScreen game | Just newGame <- change now game -> do
            putLocalGame newGame
            pure $ Just { from: NonEmptyList.head game.fields, to: NonEmptyList.head newGame.fields }
          _ -> pure Nothing

      -- Changes which move is shown. The game itself stays the same.
      browseHistory :: (forall r. History.WithHistory r -> History.WithHistory r) -> Hooks.HookM m Unit
      browseHistory change = do
        currentScreen <- Hooks.get screenId
        case currentScreen of
          OnlineGameScreen game -> Hooks.put screenId $ OnlineGameScreen $ change game
          LocalGameScreen game -> putLocalGame $ change game
          _ -> pure unit

      playLocalGame isAllowed pos = do
        step <- updateLocalGame \now game -> if isAllowed game then LocalGame.play pos now game else Nothing
        when (isJust step) moveSound
        pure step

    ai <- useAI $ playLocalGame LocalGame.isAITurn

    let
      requestAIMove = do
        currentScreen <- Hooks.get screenId
        case currentScreen of
          LocalGameScreen game | LocalGame.isAITurn game -> ai.requestMove $ NonEmptyList.head game.fields
          _ -> pure unit

      -- A human changed the position.
      followStep = traverse_ \step -> do
        ai.update step
        requestAIMove

      -- A move the AI is choosing isn't needed anymore.
      continueFromShown = do
        step <- updateLocalGame LocalGame.continueFromShown
        when (isJust step) ai.stop
        followStep step

      showLocalGame game = do
        ai.stop
        ai.sync $ NonEmptyList.head game.fields
        requestAIMove

      changeAIPlayer player = do
        void $ updateLocalGame \_ game -> Just game { ai = player }
        ai.stop
        requestAIMove

      -- Everything sent without a connection would be lost, and before the init
      -- message the server's view of our subscriptions is unknown.
      send request = do
        isConnected <- Hooks.get connectedId
        when isConnected $ Hooks.raise outputToken request

      -- The server closes the connection when we subscribe to the same game twice
      -- or unsubscribe from a game we aren't subscribed to. So the state always
      -- changes together with the subscription.
      previewGame gameId = do
        hidePreview
        isConnected <- Hooks.get connectedId
        isWatched <- eq (Just gameId) <$> Hooks.get watchingGameIdId
        -- The game might have left the list since the cursor entered it, and then
        -- nothing would hide the preview.
        isOngoing <- Map.member gameId <$> Hooks.get gamesId
        isListed <- isInProfile gameId <$> Hooks.get screenId
        when (isConnected && (isOngoing || isListed) && not isWatched) do
          send $ Message.SubscribeRequest gameId
          Hooks.put previewId $ Just $ OnlinePreview gameId Nothing

      -- The position is the one which is shown when the game is opened.
      previewLocalGame = do
        hidePreview
        currentScreen <- Hooks.get screenId
        saved <- Hooks.get savedLocalGameId
        now <- liftEffect Now.now
        case currentScreen of
          LocalGameScreen _ -> pure unit
          _ -> for_ (saved >>= LocalGame.fromPersistent now) $
            Hooks.put previewId <<< Just <<< LocalPreview <<< History.shownFields

      previewIsInProfile = do
        currentPreview <- Hooks.get previewId
        currentScreen <- Hooks.get screenId
        pure case currentPreview of
          Just (OnlinePreview gameId _) -> isInProfile gameId currentScreen
          _ -> false

      hidePreview = do
        currentPreview <- Hooks.get previewId
        case currentPreview of
          Just (OnlinePreview gameId _) -> send $ Message.UnsubscribeRequest gameId
          _ -> pure unit
        when (isJust currentPreview) $ Hooks.put previewId Nothing

      -- Unsubscribing from a game that isn't watched is an error, so it's
      -- forgotten at the same time. The previewed game might be the next one to
      -- watch, so its subscription ends as well.
      unsubscribe = do
        hidePreview
        oldGameId <- Hooks.get watchingGameIdId
        Hooks.put watchingGameIdId Nothing
        for_ oldGameId $ send <<< Message.UnsubscribeRequest

      -- Requests the shown page of the shown profile.
      loadProfile = do
        currentScreen <- Hooks.get screenId
        case currentScreen of
          ProfileScreen profile -> do
            isConnected <- Hooks.get connectedId
            Hooks.put screenId $ ProfileScreen profile { loading = if isConnected then Profile.Requested else Profile.NotRequested }
            send $ Message.GetProfileRequest profile.playerId profile.page
          _ -> pure unit

      -- Something has changed in the profiles of the given players.
      refreshProfile playerIds = do
        currentScreen <- Hooks.get screenId
        case currentScreen of
          ProfileScreen profile | Array.elem profile.playerId playerIds -> loadProfile
          _ -> pure unit

      open route = do
        unsubscribe
        case route of
          Route.Home -> Hooks.put screenId HomeScreen
          -- The game is shown when the server sends it.
          Route.Game gameId -> do
            Hooks.put watchingGameIdId $ Just gameId
            send $ Message.SubscribeRequest gameId
          Route.LocalGame -> do
            saved <- Hooks.get savedLocalGameId
            now <- liftEffect Now.now
            case saved >>= LocalGame.fromPersistent now of
              Just game -> do
                Hooks.put screenId $ LocalGameScreen game
                showLocalGame game
              Nothing -> Hooks.put screenId HomeScreen
          Route.DrawSettings -> Hooks.put screenId DrawSettingsScreen
          Route.Profile playerId page -> do
            Hooks.modify_ screenId \oldScreen -> ProfileScreen case oldScreen of
              ProfileScreen profile | profile.playerId == playerId -> profile { page = page }
              _ -> Profile.init playerId page
            loadProfile

      navigate route = do
        open route
        liftEffect $ Route.push route

      startLocalGame config aiPlayer = do
        unsubscribe
        openingMoves <- liftEffect $ Opening.moves config.opening config.size.width config.size.height
        now <- liftEffect Now.now
        let game = LocalGame.start now config aiPlayer openingMoves
        putLocalGame game
        showLocalGame game
        liftEffect $ Route.push Route.LocalGame

      saveSgf = do
        currentScreen <- Hooks.get screenId
        for_ (screenFields currentScreen) $ liftEffect <<< saveFile "game.sgf" <<< Sgf.fieldsToSgf

      removeLocalGame = do
        UsePersistentState.put localGameKey savedLocalGameId (Nothing :: Maybe PersistentLocalGame)
        ai.stop
        currentScreen <- Hooks.get screenId
        case currentScreen of
          LocalGameScreen _ -> navigate Route.Home
          _ -> pure unit

    previewable <- usePreview previewGame hidePreview

    Hooks.useLifecycleEffect do
      subscriptionId <- Hooks.subscribe $ HS.makeEmitter \push -> do
        target <- Window.toEventTarget <$> HTML.window
        listener <- EET.eventListener \event -> do
          -- Inputs use these keys on their own, and so does the history slider.
          let inInput = isJust $ Event.target event >>= HTMLInputElement.fromEventTarget
          for_ (KeyboardEvent.fromEvent event) \ke -> case KeyboardEvent.key ke of
            "ArrowLeft" | not inInput -> push $ browseHistory (History.browse (-1))
            "ArrowRight" | not inInput -> push $ browseHistory (History.browse 1)
            "Home" | not inInput -> push $ browseHistory (History.showMove 0)
            "End" | not inInput -> push $ browseHistory \game -> History.showMove (History.lastMove game) game
            "s" | KeyboardEvent.ctrlKey ke -> do
              Event.preventDefault event
              push saveSgf
            _ -> pure unit
        EET.addEventListener (wrap "keydown") listener false target
        pure $ EET.removeEventListener (wrap "keydown") listener false target
      pure $ Just $ Hooks.unsubscribe subscriptionId

    let
      handleMessage = case _ of
        Message.InitResponse playerIdInput playersInput openGamesInput gamesInput -> do
          Hooks.put connectedId true
          Hooks.put activePlayerIdId playerIdInput
          Hooks.put openGamesId openGamesInput
          Hooks.put gamesId gamesInput
          Hooks.put playersId playersInput
          -- A signed in player is asked again after this message if it's still
          -- needed. A registration doesn't depend on the connection, but the
          -- answer to a check might have been lost.
          prompt <- Hooks.get nicknamePromptId
          case prompt of
            Just { registration: Just _, availability } | isNothing playerIdInput ->
              case availability of
                AvailabilityChecking nickname -> send $ Message.CheckNicknameRequest nickname
                _ -> pure unit
            _ -> Hooks.put nicknamePromptId Nothing
          for_ watchingGameId \gameId ->
            if Map.member gameId gamesInput then
              send $ Message.SubscribeRequest gameId
            else case screen of
              OnlineGameScreen game | game.gameId == gameId && isNothing game.result -> do
                -- The game ended while we were disconnected, so ask for
                -- its result. If the server doesn't know the game it
                -- closes the connection, and the reset screen keeps us
                -- from asking again and again.
                Hooks.put screenId HomeScreen
                send $ Message.SubscribeRequest gameId
              _ -> Hooks.put watchingGameIdId Nothing
          case screen of
            ProfileScreen { loading } | loading /= Profile.Failed -> loadProfile
            _ -> pure unit
        Message.PingResponse -> pure unit
        Message.GameInitResponse gameId game moves _ drawOffer timeLeft result ->
          if Just gameId == watchingGameId then do
            -- The time by our clock, since the server's one might differ.
            now <- liftEffect Now.now
            let newGame = OnlineGame.fromServer now gameId game moves drawOffer timeLeft result
            -- After a reconnection the same move stays on the screen.
            Hooks.modify_ screenId \oldScreen -> OnlineGameScreen case oldScreen of
              OnlineGameScreen { gameId: oldGameId, shownMove: Just move } | oldGameId == gameId -> History.showMove move newGame
              _ -> newGame
            liftEffect $ Route.push $ Route.Game gameId
          else
            -- Nobody waits for it if the cursor has already left the game.
            Hooks.modify_ previewId $ map \currentPreview ->
              if isPreviewOf gameId currentPreview then
                -- The clocks aren't shown, so the time doesn't matter.
                OnlinePreview gameId $ Just (OnlineGame.fromServer bottom gameId game moves drawOffer timeLeft result).fields
              else currentPreview
        Message.AuthUrlResponse url authCookie -> liftEffect $ do
          window <- HTML.window
          storage <- Window.localStorage window
          setItem "kropki_auth" authCookie storage
          location <- Window.location window
          Location.assign url location
        Message.AuthResponse playerId cookie -> do
          Hooks.put activePlayerIdId $ Just playerId
          Hooks.put nicknamePromptId Nothing
          liftEffect do
            setCookie cookie
            storage <- Window.localStorage =<< HTML.window
            removeItem "kropki_auth" storage
        Message.ChooseNicknameResponse { registration, suggestion } -> do
          Hooks.put registrationExpiredId false
          Hooks.put nicknamePromptId $ Just { registration, suggestion, availability: AvailabilityInit }
        Message.RegistrationExpiredResponse -> do
          Hooks.put nicknamePromptId Nothing
          Hooks.put registrationExpiredId true
        Message.PlayerJoinedResponse playerId player ->
          Hooks.modify_ playersId $ Map.insert playerId player
        Message.PlayerLeftResponse playerId ->
          Hooks.modify_ playersId $ Map.delete playerId
        Message.CreateResponse gameId openGame ->
          Hooks.modify_ openGamesId $ Map.insert gameId openGame
        Message.CloseResponse gameId ->
          Hooks.modify_ openGamesId $ Map.delete gameId
        Message.StartResponse gameId game -> do
          Hooks.modify_ openGamesId $ Map.delete gameId
          Hooks.modify_ gamesId $ Map.insert gameId game
          when (activePlayerId == Just game.redPlayerId || activePlayerId == Just game.blackPlayerId) $ open $ Route.Game gameId
        Message.PutPointResponse gameId { coordinate: { x, y }, player } _ timeLeft ->
          case screen of
            OnlineGameScreen game | game.gameId == gameId -> do
              moveSound
              now <- liftEffect Now.now
              Hooks.put screenId $ OnlineGameScreen game
                { puttingTime = now
                , timeLeft = Clocks.fromMillis timeLeft
                , drawOffer = Nothing
                , fields = OnlineGame.putPoint (Tuple x y) (unwrap player) game.fields
                }
            _ ->
              Hooks.modify_ previewId $ map case _ of
                OnlinePreview previewedId (Just fields) | previewedId == gameId ->
                  OnlinePreview gameId $ Just $ OnlineGame.putPoint (Tuple x y) (unwrap player) fields
                other -> other
        Message.DrawResponse gameId color offer ->
          Hooks.modify_ screenId $ modifyOnlineGame gameId _ { drawOffer = if offer then Just color else Nothing }
        Message.GameResultResponse gameId timeLeft result -> do
          Hooks.modify_ gamesId $ Map.delete gameId
          -- The game isn't in the list anymore.
          currentPreview <- Hooks.get previewId
          when (maybe false (isPreviewOf gameId) currentPreview) hidePreview
          case screen of
            OnlineGameScreen game | game.gameId == gameId -> do
              resignation.cancel
            _ -> pure unit
          Hooks.modify_ screenId $ modifyOnlineGame gameId _ { result = Just result, timeLeft = Clocks.fromMillis timeLeft }
        Message.NicknameChangedResponse playerId player -> do
          let
            rename :: forall r. { redPlayerId :: Message.PlayerId, blackPlayerId :: Message.PlayerId, redPlayer :: Message.Player, blackPlayer :: Message.Player | r } -> { redPlayerId :: Message.PlayerId, blackPlayerId :: Message.PlayerId, redPlayer :: Message.Player, blackPlayer :: Message.Player | r }
            rename game = game
              { redPlayer = if game.redPlayerId == playerId then player else game.redPlayer
              , blackPlayer = if game.blackPlayerId == playerId then player else game.blackPlayer
              }
          when (activePlayerId == Just playerId) $ Hooks.put nicknamePromptId Nothing
          Hooks.modify_ playersId $ Map.insert playerId player
          Hooks.modify_ gamesId $ map rename
          Hooks.modify_ openGamesId $ map \openGame -> if openGame.playerId == playerId then openGame { player = player } else openGame
          Hooks.modify_ screenId $ case _ of
            OnlineGameScreen game -> OnlineGameScreen $ rename game
            other -> other
          refreshProfile [ playerId ]
        Message.NicknameAvailableResponse nickname available ->
          -- An available nickname might be taken by the time it's chosen.
          Hooks.modify_ nicknamePromptId $ map \prompt ->
            if Nickname.checkedNickname prompt.availability == Just nickname then
              prompt { availability = (if available then AvailabilityAvailable else AvailabilityTaken) nickname }
            else prompt
        Message.RatingsUpdatedResponse _ redPlayerId redPlayer blackPlayerId blackPlayer -> do
          -- The players might be offline already.
          Hooks.modify_ playersId
            $ Map.update (const $ Just redPlayer) redPlayerId
                <<< Map.update (const $ Just blackPlayer) blackPlayerId
          -- The game that has just finished is there.
          refreshProfile [ redPlayerId, blackPlayerId ]
        Message.ProfileResponse content -> do
          wasListed <- previewIsInProfile
          Hooks.modify_ screenId case _ of
            ProfileScreen profile -> ProfileScreen $ Profile.receive content profile
            other -> other
          -- The game might not be in the list anymore.
          isListed <- previewIsInProfile
          when (wasListed && not isListed) hidePreview

    Hooks.useQuery queryToken case _ of
      OpenRoute route a -> open route $> Just a
      Disconnected a -> do
        Hooks.put connectedId false
        Hooks.modify_ screenId case _ of
          ProfileScreen profile | profile.loading == Profile.Requested -> ProfileScreen profile { loading = Profile.Failed }
          other -> other
        -- The subscription is gone with the connection.
        hidePreview
        pure $ Just a
      ReceiveMessage response a -> handleMessage response $> Just a

    let
      activePlayer = activePlayerId >>= flip Map.lookup players

      drawSettings = if dark then withColors darkColors savedDrawSettings else savedDrawSettings

      header = map (HH.fromPlainHTML <<< gameHeader i18n drawSettings) case screen of
        OnlineGameScreen game ->
          [ { gameId: game.gameId
            , redName: Message.displayName game.redPlayer
            , blackName: Message.displayName game.blackPlayer
            , puttingTime: game.puttingTime
            , timeLeft: game.timeLeft
            , finished: isJust game.result
            , winner: game.result >>= Message.winner
            , thinking: false
            , field: NonEmptyList.head game.fields
            , shownField: History.shownField game
            }
          ]
        LocalGameScreen game ->
          [ { gameId: "local"
            , redName: localPlayerName i18n game.ai Red
            , blackName: localPlayerName i18n game.ai Black
            , puttingTime: game.puttingTime
            , timeLeft: game.timeLeft
            , finished: isJust game.result
            , winner: game.result >>= Message.winner
            , thinking: ai.thinking
            , field: NonEmptyList.head game.fields
            , shownField: History.shownField game
            }
          ]
        _ -> []

      onlineGameActions :: OnlineGame -> Player -> Array _
      onlineGameActions game color =
        let
          isMyOffer = game.drawOffer == Just (wrap color)
          isOpponentOffer = isJust game.drawOffer && not isMyOffer
          drawClass
            | isMyOffer = " btn-draw-offered"
            | isOpponentOffer = " btn-draw-opponent"
            | otherwise = ""
        in
          [ HH.button
              [ cls $ "btn btn-small" <> if resignation.pending == Just game.gameId then " btn-confirm" else ""
              , HP.type_ HP.ButtonButton
              , HP.disabled $ not connected
              , HE.onClick \_ -> resignation.confirm game.gameId $ send $ Message.ResignRequest game.gameId
              ]
              [ HH.text i18n.resign ]
          , HH.button
              [ cls $ "btn btn-small" <> drawClass
              , HP.type_ HP.ButtonButton
              , HP.disabled $ not connected
              , HE.onClick \_ -> do
                  when isMyOffer $ Hooks.modify_ screenId $ modifyOnlineGame game.gameId _ { drawOffer = Nothing }
                  send $ Message.DrawRequest game.gameId
              ]
              [ HH.text i18n.draw ]
          ]

      gameActions = case screen of
        OnlineGameScreen game | isNothing game.result ->
          maybe [] (onlineGameActions game) $ OnlineGame.playerColor activePlayerId game
        LocalGameScreen game ->
          [ HH.select
              [ HP.id "ai-player"
              , cls "ai-player"
              , HPA.label i18n.whoPlays
              , HP.title i18n.whoPlays
              , HE.onSelectedIndexChange \index -> for_ (Array.index (aiPlayers i18n) index) \{ player } -> changeAIPlayer player
              ]
              $ aiPlayers i18n <#> \{ player, text } -> HH.option [ HP.selected $ player == game.ai ] [ HH.text text ]
          ]
        _ -> []

      handleMenu = case _ of
        Menu.SignIn rememberMe -> do
          Hooks.put registrationExpiredId false
          send $ Message.GetAuthUrlRequest rememberMe
        Menu.SignInTest name -> send $ Message.AuthTestRequest name
        Menu.SignOut -> do
          send Message.SignOutRequest
          Hooks.put activePlayerIdId Nothing
          Hooks.put nicknamePromptId Nothing
          liftEffect $ setCookie "kropki=; Path=/; Expires=Thu, 01 Jan 1970 00:00:01 GMT;"
        Menu.OpenDrawSettings -> navigate Route.DrawSettings
        Menu.SaveSgf -> saveSgf
        Menu.SetSound enabled -> UsePersistentState.put soundKey soundId enabled
        Menu.SetLanguage newLanguage -> UsePersistentState.put languageKey chosenLanguageId $ Just newLanguage

      handleSidePanel = case _ of
        SidePanel.WatchGame gameId -> when (Just gameId /= watchingGameId) $ open $ Route.Game gameId
        SidePanel.JoinGame gameId -> send $ Message.JoinRequest gameId
        SidePanel.ContinueLocalGame -> case screen of
          LocalGameScreen _ -> pure unit
          _ -> navigate Route.LocalGame
        SidePanel.RemoveLocalGame -> removeLocalGame
        SidePanel.PreviewGame gameId -> previewGame gameId
        SidePanel.PreviewLocalGame -> previewLocalGame
        SidePanel.HidePreview -> hidePreview
        SidePanel.OpenProfile playerId -> navigate $ Route.Profile playerId 0

      showMove move = browseHistory (History.showMove move)

      board fields bar pointer onClick =
        HH.div
          [ cls "game" ]
          [ HH.div
              [ cls "board" ]
              [ HH.slot _field unit fieldComponent { canvasId: "canvas", fields, pointer, drawSettings } \(Click pos) -> when pointer $ onClick pos ]
          , bar
          ]

      previewBoard shownPreview fields =
        let
          field = NonEmptyList.head fields
          -- The preview must not cover the names in the list it's for.
          besideProfile = case shownPreview of
            OnlinePreview gameId _ -> isInProfile gameId screen
            LocalPreview _ -> false
        in
          HH.div
            [ cls $ "board game-preview" <> if besideProfile then " game-preview-right" else ""
            , HPA.hidden "true"
            , HP.style $ "aspect-ratio: " <> show (Field.width field) <> " / " <> show (Field.height field)
            ]
            [ HH.slot_ _preview unit fieldComponent { canvasId: "preview-canvas", fields, pointer: false, drawSettings: previewDrawSettings drawSettings } ]

      continueButton :: LocalGame -> _
      continueButton game =
        HH.button
          [ cls "btn btn-small"
          , HP.type_ HP.ButtonButton
          , HP.title i18n.continueFromHereHint
          , HPA.disabled $ show $ History.isLatestShown game
          , HE.onClick $ const continueFromShown
          ]
          [ HH.text i18n.continueFromHere ]

      setAvailability availability = Hooks.modify_ nicknamePromptId $ map _ { availability = availability }

      nicknamePage { registration, suggestion, availability } =
        HH.slot _nickname unit Nickname.nicknameComponent { i18n, suggestion, availability, connected, canCancel: isJust registration } case _ of
          Nickname.ResetCheck -> setAvailability AvailabilityInit
          Nickname.CheckNickname nickname -> do
            setAvailability $ AvailabilityChecking nickname
            send $ Message.CheckNicknameRequest nickname
          Nickname.ChooseNickname nickname -> send $ Message.ChooseNicknameRequest nickname registration
          Nickname.Cancel -> Hooks.put nicknamePromptId Nothing

      -- Nothing should get in the way of the player's own game.
      inOwnGame = case screen of
        OnlineGameScreen game -> isJust $ OnlineGame.playerColor activePlayerId game
        _ -> false

      content = case nicknamePrompt of
        Just prompt | not inOwnGame -> nicknamePage prompt
        _ -> screenContent

      screenContent = case screen of
        OnlineGameScreen game ->
          board (History.shownFields game) (historyBar i18n (History.progress game) showMove []) (connected && OnlineGame.canPlay activePlayerId game) \pos@(Tuple x y) -> do
            now <- liftEffect Now.now
            let player = Field.nextPlayer $ NonEmptyList.head game.fields
            Hooks.put screenId $ OnlineGameScreen game
              { puttingTime = now
              , timeLeft = Clocks.nextMove game.config.time $ Clocks.spend player (Instant.diff now game.puttingTime) game.timeLeft
              , fields = OnlineGame.putPoint pos player game.fields
              }
            send $ Message.PutPointRequest game.gameId { x, y }
        LocalGameScreen game ->
          board (History.shownFields game) (historyBar i18n (History.progress game) showMove [ continueButton game ]) (not ai.thinking && LocalGame.canPlay game) \pos ->
            playLocalGame LocalGame.canPlay pos >>= followStep
        DrawSettingsScreen ->
          HH.slot _drawSettings unit DrawSettings.drawSettingsComponent { i18n, drawSettings: savedDrawSettings, darkColors, dark } \(DrawSettings.UpdateSettings settings) -> do
            UsePersistentState.put drawSettingsKey drawSettingsId settings.drawSettings
            UsePersistentState.put darkColorsKey darkColorsId settings.darkColors
            navigate Route.Home
        ProfileScreen profile -> Profile.profilePage i18n drawSettings profile previewable case _ of
          Profile.OpenPage page -> navigate $ Route.Profile profile.playerId page
          Profile.OpenGame gameId -> open $ Route.Game gameId
          Profile.Retry -> loadProfile
        HomeScreen ->
          HH.slot _createGame unit CreateGame.createGameComponent { i18n, activePlayerId, openGames } case _ of
            CreateGame.CreateGame config color -> send $ Message.CreateRequest config $ wrap color
            CreateGame.StartLocalGame config aiPlayer -> startLocalGame config aiPlayer
            CreateGame.CloseGame gameId -> send $ Message.CloseRequest gameId

    Hooks.pure $ HH.div
      [ cls "app-root" ]
      [ HH.header
          [ cls "top-bar" ]
          $
            [ HH.button
                [ cls "logo-link"
                , HP.type_ HP.ButtonButton
                , HE.onClick $ const $ navigate Route.Home
                ]
                [ HH.img [ HP.src "logo.svg", HP.alt "", HP.width 24, HP.height 24 ]
                , HH.text "Kropki"
                ]
            ]
              <> header
              <>
                [ HH.div
                    [ cls "top-bar-right" ]
                    $ (if connected then [] else [ HH.span [ cls "reconnecting" ] [ HH.text i18n.reconnecting ] ])
                        <> (if registrationExpired then [ HH.span [ cls "reconnecting" ] [ HH.text i18n.signInAgain ] ] else [])
                        <> gameActions
                        <> [ HH.slot _menu unit Menu.menuComponent { i18n, language, player: activePlayer, canSave: isJust $ screenFields screen, sound } handleMenu ]
                ]
      , HH.div
          [ cls "main-content" ]
          [ HH.slot _sidePanel unit SidePanel.sidePanelComponent
              { i18n
              , activePlayerId
              , games
              , openGames
              , players
              , localGame: savedLocalGame <#> \{ config, ai: aiPlayer } -> { config: LocalGame.configFromPersistent config, withAI: isJust aiPlayer }
              , shownGameId: case screen of
                  OnlineGameScreen game -> Just game.gameId
                  _ -> Nothing
              , localGameShown: case screen of
                  LocalGameScreen _ -> true
                  _ -> false
              , shownPlayerId: case screen of
                  ProfileScreen { playerId } -> Just playerId
                  _ -> Nothing
              , drawSettings
              }
              handleSidePanel
          , HH.main [ cls "main-area" ] $ [ content ] <> foldMap (\shown -> foldMap (pure <<< previewBoard shown) $ previewFields shown) preview
          ]
      ]
