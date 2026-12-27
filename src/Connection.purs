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
import Data.Argonaut (decodeJson, encodeJson, parseJson, stringify)
import Data.Either (either, hush)
import Data.Foldable (for_)
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Aff as Aff
import Effect.Class (liftEffect)
import Effect.Class.Console as Console
import Effect.Exception as Exception
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Foreign (readString)
import Message as Message
import Web.Event.EventTarget as EET
import Web.Socket.Event.EventTypes as WSET
import Web.Socket.Event.MessageEvent as ME
import Web.Socket.WebSocket as WS

data SocketEvent
  = SocketMessage Message.Response
  | SocketClosed

producer :: Ref WS.WebSocket -> Effect WS.WebSocket -> CR.Producer SocketEvent Aff Unit
producer socketRef socketEffect = CRA.produce \emitter ->
  let
    addListeners = do
      messageListener <- EET.eventListener \ev ->
        for_ (ME.fromEvent ev) \msgEvent ->
          for_ (hush $ runExcept $ readString $ ME.data_ msgEvent) \msg -> do
            response <- either
              (\e -> Exception.throwException $ Exception.error $ "Invalid response: " <> show e)
              pure
              (parseJson msg >>= decodeJson)
            emit emitter $ SocketMessage response
      closeListener <- EET.eventListener $ const do
        Console.warn "WebSocket is disconnected"
        emit emitter SocketClosed
        Aff.launchAff_ do
          Aff.delay (Milliseconds 1000.0)
          liftEffect do
            newSocket <- socketEffect
            Ref.write newSocket socketRef
            addListeners
      eventTarget <- WS.toEventTarget <$> Ref.read socketRef
      EET.addEventListener WSET.onMessage messageListener false eventTarget
      EET.addEventListener WSET.onClose closeListener true eventTarget
  in
    addListeners

send :: Ref WS.WebSocket -> Message.Request -> Effect Unit
send socketRef message = Ref.read socketRef >>= \socket -> WS.sendString socket $ stringify $ encodeJson message
