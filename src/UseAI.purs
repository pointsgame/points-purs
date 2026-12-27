-- | A hook that asks the AI worker for moves in local games.
module UseAI
  ( AI
  , Step
  , UseAI
  , useAI
  ) where

import Prelude

import AIWorker (AIWorker)
import AIWorker as AIWorker
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (for_, traverse_)
import Data.List as List
import Data.Maybe (Maybe(..), maybe)
import Data.Tuple (Tuple(..), snd)
import Data.Tuple.Nested ((/\))
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Class.Console as Console
import Effect.Ref as Ref
import Field (Field, Pos)
import Field as Field
import Halogen.Hooks as Hooks
import Halogen.Subscription as HS
import Player (Player(..))

-- | Time in milliseconds the AI is allowed to think about a move.
thinkingTime :: Int
thinkingTime = 3000

-- | A change of the position. One of the fields continues the other one.
type Step = { from :: Field, to :: Field }

-- | All actions read the state when they are run, so it's fine to keep them
-- | between renders.
type AI m =
  { -- | The position must not be changed while the AI is thinking.
    thinking :: Boolean
  , isThinking :: Hooks.HookM m Boolean
  -- | Forgets the requested move.
  , stop :: Hooks.HookM m Unit
  -- | Another game is shown.
  , sync :: Field -> Hooks.HookM m Unit
  -- | Points were put or taken back.
  , update :: Step -> Hooks.HookM m Unit
  -- | Asks for a move in the current position.
  , requestMove :: Field -> Hooks.HookM m Unit
  }

type UseAI =
  Hooks.UseState Boolean
    Hooks.<> Hooks.UseRef (Maybe AIWorker)
    Hooks.<> Hooks.UseRef Int
    Hooks.<> Hooks.Pure

-- | `makeMove` puts a point chosen by the AI, unless it isn't needed anymore.
-- | It's kept between renders, so it must not rely on values from a render.
useAI :: forall m. MonadEffect m => (Pos -> Hooks.HookM m (Maybe Step)) -> Hooks.Hook m UseAI (AI m)
useAI makeMove = Hooks.do
  thinking /\ thinkingId <- Hooks.useState false
  _ /\ workerRef <- Hooks.useRef (Nothing :: Maybe AIWorker)
  -- How many analyses the worker hasn't answered yet. It answers in order, so
  -- only the last one is for the current position.
  _ /\ analysesRef <- Hooks.useRef 0

  let
    putPoint (Tuple (Tuple x y) player) = AIWorker.PutPoint { x, y } player

    -- Replays the whole field into the worker from scratch.
    -- The AI plays with half a point of komi for whoever moves second.
    replay field worker = liftEffect do
      let
        moves = Array.reverse $ Array.fromFoldable $ Field.moves field
        firstPlayer = maybe (Field.nextPlayer field) snd $ Array.head moves
        komiX2 = if firstPlayer == Red then -1 else 1
      AIWorker.post worker $ AIWorker.Init { width: Field.width field, height: Field.height field, komiX2 }
      traverse_ (AIWorker.post worker <<< putPoint) moves

    createWorker = do
      void $ Hooks.subscribe $ HS.makeEmitter \push -> do
        worker <- AIWorker.create $ push <<< handleResponse
        Ref.write (Just worker) workerRef
        pure do
          AIWorker.terminate worker
          Ref.write Nothing workerRef
          Ref.write 0 analysesRef
      liftEffect $ Ref.read workerRef

    sync field = do
      existing <- liftEffect $ Ref.read workerRef
      worker <- maybe createWorker (pure <<< Just) existing
      for_ worker $ replay field

    update { from, to } = do
      existing <- liftEffect $ Ref.read workerRef
      case existing of
        Nothing -> sync to
        Just worker -> liftEffect do
          let added = List.length (Field.moves to) - List.length (Field.moves from)
          for_ (List.reverse $ List.take added $ Field.moves to) $ AIWorker.post worker <<< putPoint
          for_ (Array.replicate (-added) AIWorker.Undo) $ AIWorker.post worker

    handleResponse = case _ of
      Right (AIWorker.AnalyzeResponse moves) -> do
        -- The position can't change while the AI is thinking since moves are
        -- blocked, so a still-set thinking flag means the response is for
        -- the current position and the move can be applied as is, unless it
        -- was requested before and another one is awaited.
        pending <- liftEffect $ Ref.modify (_ - 1) analysesRef
        isThinking <- Hooks.get thinkingId
        when (pending == 0 && isThinking) do
          Hooks.put thinkingId false
          for_ (Array.head moves) \{ coords: { x, y } } ->
            makeMove (Tuple x y) >>= traverse_ update
      Right _ -> pure unit
      Left err -> do
        Hooks.put thinkingId false
        liftEffect $ Console.warn $ "Invalid AI worker response: " <> show err

  Hooks.pure
    { thinking
    , isThinking: Hooks.get thinkingId
    , stop: Hooks.put thinkingId false
    , sync
    , update
    , requestMove: \field -> do
        worker <- liftEffect $ Ref.read workerRef
        for_ worker \worker' -> do
          Hooks.put thinkingId true
          liftEffect do
            Ref.modify_ (_ + 1) analysesRef
            AIWorker.post worker' $ AIWorker.Analyze (Field.nextPlayer field) thinkingTime
    }
