module Main where

import Prelude

import AppComponent (Query(..), appComponent)
import Config as Config
import Connection (SocketEvent(..))
import Connection as Connection
import Control.Coroutine as CR
import Control.Monad.Trans.Class (lift)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Newtype (wrap)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff as Aff
import Effect.Class.Console as Console
import Effect.Ref as Ref
import Halogen as H
import Halogen.Aff as HA
import Halogen.Subscription as HS
import Halogen.VDom.Driver (runUI)
import Message as Message
import Route as Route
import Web.Event.EventTarget as EET
import Web.HTML as HTML
import Web.HTML.Event.PopStateEvent as PopStateEvent
import Web.HTML.History as History
import Web.HTML.Location as Location
import Web.HTML.Window as Window
import Web.Socket.WebSocket as WS
import Web.Storage.Storage (getItem)
import Web.URL.URLSearchParams as URLSearchParams

main :: Effect Unit
main = do
  window <- HTML.window
  let connect = WS.create Config.serverUrl []
  connectionRef <- Ref.new =<< connect

  searchParams <- URLSearchParams.fromString <$> (Location.search =<< Window.location window)
  -- The state survives a reload.
  previousRoute <- Route.fromForeign <$> (History.state =<< Window.history window)
  let
    maybeAuth = Tuple <$> URLSearchParams.get "code" searchParams <*> URLSearchParams.get "state" searchParams
    initialRoute = case Route.fromParams searchParams of
      Just route -> route
      Nothing | previousRoute == Just Route.LocalGame -> Route.LocalGame
      Nothing -> Route.Home
    maybeGameId = case initialRoute of
      Route.Game gameId -> Just gameId
      _ -> Nothing
  Route.replace initialRoute $ URLSearchParams.delete "code" $ URLSearchParams.delete "state" searchParams

  HA.runHalogenAff do
    body <- HA.awaitBody
    CR.runProcess $ Connection.producer connectionRef connect CR.$$ do
      input <-
        let
          read = CR.await >>= case _ of
            SocketMessage (Message.InitResponse playerId players openGames games) ->
              pure { playerId, players, openGames, games, watchingGameId: maybeGameId }
            SocketMessage other -> (Console.warn $ "Unexpected first message: " <> show other) *> read
            SocketClosed -> read
        in
          read

      H.liftEffect $ for_ maybeGameId $ Connection.send connectionRef <<< Message.SubscribeRequest

      H.liftEffect $ for_ maybeAuth \(Tuple code state) -> do
        maybeAuthCookie <- getItem "kropki_auth" =<< Window.localStorage window
        for_ maybeAuthCookie $ Connection.send connectionRef <<< Message.AuthRequest code state

      io <- lift $ runUI appComponent input body

      void $ H.liftEffect $ HS.subscribe io.messages $ Connection.send connectionRef

      -- The game is requested already.
      when (isNothing maybeGameId) $ void $ lift $ io.query $ H.mkTell $ OpenRoute initialRoute

      popStateListener <- H.liftEffect $ EET.eventListener \ev ->
        for_ (PopStateEvent.fromEvent ev) \pse -> do
          let route = fromMaybe Route.Home $ Route.fromForeign $ PopStateEvent.state pse
          Aff.launchAff_ $ void $ io.query $ H.mkTell $ OpenRoute route
      H.liftEffect $ EET.addEventListener (wrap "popstate") popStateListener false (Window.toEventTarget window)

      CR.consumer \event -> do
        void $ io.query $ H.mkTell $ case event of
          SocketMessage response -> ReceiveMessage response
          SocketClosed -> Disconnected
        pure Nothing
