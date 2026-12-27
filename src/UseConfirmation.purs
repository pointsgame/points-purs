-- | A hook for actions that have to be repeated shortly to take effect.
module UseConfirmation
  ( Confirmation
  , UseConfirmation
  , useConfirmation
  ) where

import Prelude

import Data.Foldable (traverse_)
import Data.Maybe (Maybe(..))
import Data.Time.Duration (Milliseconds(..))
import Data.Tuple.Nested ((/\))
import Effect.Aff as Aff
import Effect.Aff.Class (class MonadAff, liftAff)
import Effect.Class (liftEffect)
import Effect.Ref as Ref
import Halogen as H
import Halogen.Hooks as Hooks

type Confirmation a m =
  { -- | What waits for a confirmation.
    pending :: Maybe a
  -- | Runs the action if the subject is already pending. Otherwise makes it
  -- | pending for a while.
  , confirm :: a -> Hooks.HookM m Unit -> Hooks.HookM m Unit
  , cancel :: Hooks.HookM m Unit
  }

type UseConfirmation a =
  Hooks.UseState (Maybe a)
    Hooks.<> Hooks.UseRef (Maybe H.ForkId)
    Hooks.<> Hooks.Pure

timeout :: Milliseconds
timeout = Milliseconds 3000.0

useConfirmation :: forall a m. Eq a => MonadAff m => Hooks.Hook m (UseConfirmation a) (Confirmation a m)
useConfirmation = Hooks.do
  pending /\ pendingId <- Hooks.useState Nothing
  _ /\ timerRef <- Hooks.useRef Nothing
  let
    cancel = do
      traverse_ Hooks.kill =<< liftEffect (Ref.read timerRef)
      Hooks.put pendingId Nothing

    confirm subject action = do
      current <- Hooks.get pendingId
      cancel
      if current == Just subject then action
      else do
        Hooks.put pendingId $ Just subject
        timer <- Hooks.fork do
          liftAff $ Aff.delay timeout
          Hooks.put pendingId Nothing
        liftEffect $ Ref.write (Just timer) timerRef

  Hooks.pure { pending, confirm, cancel }
