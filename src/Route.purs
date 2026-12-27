-- | Pages of the application and their representation in the browser history.
module Route
  ( Route(..)
  , fromForeign
  , push
  , replace
  ) where

import Prelude

import Data.Argonaut (class DecodeJson, class EncodeJson, Json, JsonDecodeError(..), decodeJson, encodeJson, jsonEmptyObject, (.:), (:=), (~>))
import Data.Either (Either(..), hush)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Foreign (Foreign, unsafeFromForeign, unsafeToForeign)
import Message (GameId)
import Web.HTML as HTML
import Web.HTML.History as History
import Web.HTML.Location as Location
import Web.HTML.Window as Window
import Web.URL.URLSearchParams as URLSearchParams

data Route
  = Home
  | Game GameId
  | LocalGame
  | DrawSettings
  | Profile

derive instance Eq Route

-- The history outlives a page load, so its entries might have been written by
-- another version of the application and must not depend on how the compiler
-- represents the type.
instance EncodeJson Route where
  encodeJson = case _ of
    Home -> page "Home" jsonEmptyObject
    Game gameId -> page "Game" $ "gameId" := gameId ~> jsonEmptyObject
    LocalGame -> page "LocalGame" jsonEmptyObject
    DrawSettings -> page "DrawSettings" jsonEmptyObject
    Profile -> page "Profile" jsonEmptyObject
    where
    page name rest = "page" := (name :: String) ~> rest

instance DecodeJson Route where
  decodeJson json = do
    obj <- decodeJson json
    page <- obj .: "page"
    case page of
      "Home" -> pure Home
      "Game" -> Game <$> obj .: "gameId"
      "LocalGame" -> pure LocalGame
      "DrawSettings" -> pure DrawSettings
      "Profile" -> pure Profile
      other -> Left $ UnexpectedValue $ encodeJson other

-- | Reads the state of a history entry.
fromForeign :: Foreign -> Maybe Route
fromForeign state = hush $ decodeJson (unsafeFromForeign state :: Json)

title :: History.DocumentTitle
title = History.DocumentTitle "kropki"

-- | Adds a history entry.
push :: Route -> Effect Unit
push route = do
  window <- HTML.window
  location <- Window.location window
  history <- Window.history window
  params <- URLSearchParams.fromString <$> Location.search location
  path <- Location.pathname location
  let
    -- A game is shown again after going back to it or reconnecting, and that
    -- must not add entries.
    alreadyThere = case route of
      Game gameId -> URLSearchParams.get "game" params == Just gameId
      _ -> false
    newParams = case route of
      Game gameId -> URLSearchParams.set "game" gameId params
      _ -> URLSearchParams.delete "game" params
  unless alreadyThere $ History.pushState (toForeign route) title (toUrl path newParams) history

-- | Replaces the current history entry.
replace :: Route -> URLSearchParams.URLSearchParams -> Effect Unit
replace route params = do
  window <- HTML.window
  location <- Window.location window
  history <- Window.history window
  path <- Location.pathname location
  History.replaceState (toForeign route) title (toUrl path params) history

toForeign :: Route -> Foreign
toForeign = unsafeToForeign <<< encodeJson

toUrl :: String -> URLSearchParams.URLSearchParams -> History.URL
toUrl path params =
  let
    search = URLSearchParams.toString params
  in
    History.URL $ path <> if search == "" then "" else "?" <> search
