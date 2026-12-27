-- | A hook that plays local games with the AI worker.
module UseAI
  ( AI
  , UseAI
  , useAI
  ) where

import Prelude

import AIWorker (AIWorker)
import AIWorker as AIWorker
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.List as List
import Data.Maybe (Maybe(..), isJust, maybe)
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

-- | All actions take the current position. They read the state when they are
-- | run, so it's fine to keep them between renders.
type AI m =
  { enabled :: Boolean
  -- | The position must not be changed while the AI is thinking.
  , thinking :: Boolean
  , isThinking :: Hooks.HookM m Boolean
  , setEnabled :: Boolean -> Field -> Hooks.HookM m Unit
  -- | A new game is started.
  , start :: Field -> Hooks.HookM m Unit
  -- | The game is removed.
  , stop :: Hooks.HookM m Unit
  -- | The game is shown again. The AI makes the move it owes.
  , resume :: Field -> Hooks.HookM m Unit
  -- | The last point of the position has just been put.
  , pointPut :: Field -> Hooks.HookM m Unit
  -- | A point has just been taken back from the position.
  , pointUndone :: Field -> Hooks.HookM m Unit
  -- | Asks the AI for a move if it's enabled.
  , requestMove :: Field -> Hooks.HookM m Unit
  }

type UseAI =
  Hooks.UseState Boolean
    Hooks.<> Hooks.UseState Boolean
    Hooks.<> Hooks.UseRef (Maybe AIWorker)
    Hooks.<> Hooks.UseRef Int
    Hooks.<> Hooks.Pure

-- | `makeMove` puts a point chosen by the AI and returns the new position. It
-- | returns nothing if the game isn't shown, and then the AI makes its move
-- | after `resume`. It's kept between renders, so it must not rely on values
-- | from a render.
useAI :: forall m. MonadEffect m => (Pos -> Hooks.HookM m (Maybe Field)) -> Hooks.Hook m UseAI (AI m)
useAI makeMove = Hooks.do
  enabled /\ enabledId <- Hooks.useState false
  thinking /\ thinkingId <- Hooks.useState false
  _ /\ workerRef <- Hooks.useRef (Nothing :: Maybe AIWorker)
  -- How many analyses the worker hasn't answered yet. It answers in order, so
  -- only the last one is for the current position.
  _ /\ analysesRef <- Hooks.useRef 0

  let
    -- Replays the whole field into the worker from scratch.
    -- The AI plays with half a point of komi for whoever moves second.
    replay worker field = liftEffect do
      let
        moves = Array.reverse $ Array.fromFoldable $ Field.moves field
        firstPlayer = maybe (Field.nextPlayer field) snd $ Array.head moves
        komiX2 = if firstPlayer == Red then -1 else 1
      AIWorker.post worker $ AIWorker.Init { width: Field.width field, height: Field.height field, komiX2 }
      for_ moves \(Tuple (Tuple x y) player) ->
        AIWorker.post worker $ AIWorker.PutPoint { x, y } player

    -- Runs the action with the worker. If it doesn't exist yet it's created
    -- and gets the given position, and the other action is run.
    withWorker field onExisting onCreated = do
      existing <- liftEffect $ Ref.read workerRef
      case existing of
        Just worker -> onExisting worker
        Nothing -> do
          void $ Hooks.subscribe $ HS.makeEmitter \push -> do
            worker <- AIWorker.create $ push <<< handleResponse
            Ref.write (Just worker) workerRef
            pure do
              AIWorker.terminate worker
              Ref.write Nothing workerRef
              Ref.write 0 analysesRef
          created <- liftEffect $ Ref.read workerRef
          for_ created \worker -> replay worker field *> onCreated worker

    -- An incremental update. The field must already include it.
    update field request = withWorker field (\worker -> liftEffect $ AIWorker.post worker request) (const $ pure unit)

    sync field = withWorker field (_ `replay` field) (const $ pure unit)

    pointPut field = for_ (List.head $ Field.moves field) \(Tuple (Tuple x y) player) ->
      update field $ AIWorker.PutPoint { x, y } player

    analyze field = do
      let
        run worker = do
          Hooks.put thinkingId true
          liftEffect do
            Ref.modify_ (_ + 1) analysesRef
            AIWorker.post worker $ AIWorker.Analyze (Field.nextPlayer field) thinkingTime
      withWorker field run run

    handleResponse = case _ of
      Right (AIWorker.AnalyzeResponse moves) -> do
        -- The position can't change while the AI is thinking since moves are
        -- blocked, so a still-set thinking flag means the response is for
        -- the current position and the move can be applied as is, unless it
        -- was started for a previous game and another one is awaited.
        pending <- liftEffect $ Ref.modify (_ - 1) analysesRef
        isThinking <- Hooks.get thinkingId
        when (pending == 0 && isThinking) $ case Array.head moves of
          Nothing -> Hooks.put thinkingId false
          Just { coords: { x, y } } -> do
            newField <- makeMove $ Tuple x y
            when (isJust newField) $ Hooks.put thinkingId false
            for_ newField pointPut
      Right _ -> pure unit
      Left err -> do
        Hooks.put thinkingId false
        liftEffect $ Console.warn $ "Invalid AI worker response: " <> show err

  Hooks.pure
    { enabled
    , thinking
    , isThinking: Hooks.get thinkingId
    , setEnabled: \value field -> do
        Hooks.put enabledId value
        if value then withWorker field (const $ pure unit) (const $ pure unit)
        else Hooks.put thinkingId false
    , start: \field -> do
        Hooks.put thinkingId false
        sync field
    , stop: Hooks.put thinkingId false
    , resume: \field -> do
        sync field
        owesMove <- Hooks.get thinkingId
        when owesMove $ analyze field
    , pointPut
    , pointUndone: \field -> update field AIWorker.Undo
    , requestMove: \field -> do
        isEnabled <- Hooks.get enabledId
        when isEnabled $ analyze field
    }
