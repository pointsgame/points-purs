-- | A hook that tells whether the dark theme is used. The theme is chosen by the
-- | browser, see `color-scheme` in the styles.
module UseDarkTheme
  ( UseDarkTheme
  , useDarkTheme
  ) where

import Prelude

import Data.Maybe (Maybe(..))
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Class (class MonadEffect, liftEffect)
import Halogen.Hooks as Hooks
import Halogen.Subscription as HS

foreign import isDark :: Effect Boolean
-- Calls the callback each time the theme changes until the returned effect is run.
foreign import onChange :: Effect Unit -> Effect (Effect Unit)

type UseDarkTheme = Hooks.UseState Boolean Hooks.<> Hooks.UseEffect Hooks.<> Hooks.Pure

useDarkTheme :: forall m. MonadEffect m => Hooks.Hook m UseDarkTheme Boolean
useDarkTheme = Hooks.do
  dark /\ darkId <- Hooks.useState false

  Hooks.useLifecycleEffect do
    let update = Hooks.put darkId =<< liftEffect isDark
    update
    subscriptionId <- Hooks.subscribe $ HS.makeEmitter \push -> onChange $ push update
    pure $ Just $ Hooks.unsubscribe subscriptionId

  Hooks.pure dark
