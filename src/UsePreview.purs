-- | A hook for lists of games which are previewed under the cursor.
module UsePreview
  ( Hover
  , UsePreview
  , usePreview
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

-- | What to do when the cursor enters and leaves a game.
type Hover i = { onEnter :: i, onLeave :: i }

type UsePreview = Hooks.UseRef (Maybe H.ForkId) Hooks.<> Hooks.Pure

-- | How long the cursor has to stay on a game to preview it, so nothing is
-- | requested for the games it only passes by.
delay :: Milliseconds
delay = Milliseconds 150.0

-- | The parameters show and hide a preview. The result is for each game.
usePreview :: forall a m. MonadAff m => (a -> Hooks.HookM m Unit) -> Hooks.HookM m Unit -> Hooks.Hook m UsePreview (a -> Hover (Hooks.HookM m Unit))
usePreview show hide = Hooks.do
  _ /\ timerRef <- Hooks.useRef Nothing
  let
    onLeave = do
      traverse_ Hooks.kill =<< liftEffect (Ref.read timerRef)
      hide

    hover subject =
      { onEnter: do
          onLeave
          timer <- Hooks.fork do
            liftAff $ Aff.delay delay
            show subject
          liftEffect $ Ref.write (Just timer) timerRef
      , onLeave
      }

  Hooks.pure hover
