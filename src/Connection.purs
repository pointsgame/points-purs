-- | The connection to the game server, restored each time it's lost.
module Connection
  ( SocketEvent(..)
  , producer
  , send
  ) where

import Prelude

import Control.Coroutine as CR
import Control.Coroutine.Aff (emit)
import Control.Coroutine.Aff as CRA
import Control.Monad.Except (runExcept)
import Control.Monad.Rec.Class (forever)
import Data.Argonaut (decodeJson, encodeJson, parseJson, stringify)
import Data.DateTime.Instant as Instant
import Data.Either (either, hush)
import Data.Foldable (for_, traverse_)
import Data.Maybe (Maybe(..))
import Data.Newtype (wrap)
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Aff as Aff
import Effect.Class (liftEffect)
import Effect.Class.Console as Console
import Effect.Exception as Exception
import Effect.Now as Now
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Foreign (readString)
import Message as Message
import Web.Event.EventTarget as EET
import Web.HTML as HTML
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.Window as Window
import Web.Socket.Event.EventTypes as WSET
import Web.Socket.Event.MessageEvent as ME
import Web.Socket.WebSocket as WS

data SocketEvent
  = SocketMessage Message.Response
  | SocketClosed

-- | How long the server may stay silent. It sends something at least every 25
-- | seconds, so a longer silence means that the connection is lost. The browser
-- | might not notice it for a long time, e.g. after a sleep.
silenceTimeout :: Milliseconds
silenceTimeout = Milliseconds 60000.0

checkInterval :: Milliseconds
checkInterval = Milliseconds 5000.0

reconnectDelay :: Milliseconds
reconnectDelay = Milliseconds 1000.0

producer :: Ref WS.WebSocket -> Effect WS.WebSocket -> CR.Producer SocketEvent Aff Unit
producer socketRef socketEffect = CRA.produce \emitter -> do
  lastActivityRef <- Ref.new =<< Now.now
  -- Stops listening to the current socket. Empty while waiting to reconnect.
  detachRef <- Ref.new Nothing
  let
    listen = do
      -- A connection that can't be established is also checked for silence.
      touch
      messageListener <- EET.eventListener \ev -> do
        touch
        for_ (ME.fromEvent ev) \msgEvent ->
          for_ (hush $ runExcept $ readString $ ME.data_ msgEvent) \msg -> do
            response <- either
              (\e -> Exception.throwException $ Exception.error $ "Invalid response: " <> show e)
              pure
              (parseJson msg >>= decodeJson)
            emit emitter $ SocketMessage response
      closeListener <- EET.eventListener $ const do
        Console.warn "WebSocket is disconnected"
        disconnected
        Aff.launchAff_ do
          Aff.delay reconnectDelay
          liftEffect connect
      eventTarget <- WS.toEventTarget <$> Ref.read socketRef
      EET.addEventListener WSET.onMessage messageListener false eventTarget
      EET.addEventListener WSET.onClose closeListener true eventTarget
      Ref.write
        ( Just do
            EET.removeEventListener WSET.onMessage messageListener false eventTarget
            EET.removeEventListener WSET.onClose closeListener true eventTarget
        )
        detachRef

    touch = Now.now >>= flip Ref.write lastActivityRef

    connect = do
      newSocket <- socketEffect
      Ref.write newSocket socketRef
      listen

    disconnected = do
      Ref.write Nothing detachRef
      emit emitter SocketClosed

    -- The close event of a lost connection might come late, so it's not awaited.
    check = Ref.read detachRef >>= traverse_ \detach -> do
      now <- Now.now
      lastActivity <- Ref.read lastActivityRef
      when (Instant.diff now lastActivity > silenceTimeout) do
        Console.warn "WebSocket is silent, reconnecting"
        detach
        WS.close =<< Ref.read socketRef
        disconnected
        connect

  listen
  Aff.launchAff_ $ forever do
    Aff.delay checkInterval
    liftEffect check
  -- Timers of a hidden tab might be paused, so don't wait for the next one.
  visibilityListener <- EET.eventListener $ const check
  document <- Window.document =<< HTML.window
  EET.addEventListener (wrap "visibilitychange") visibilityListener false $ HTMLDocument.toEventTarget document

send :: Ref WS.WebSocket -> Message.Request -> Effect Unit
send socketRef message = Ref.read socketRef >>= \socket -> WS.sendString socket $ stringify $ encodeJson message
