-- | Pages of the application and their representation in the browser history.
module Route
  ( Route(..)
  , fromForeign
  , fromParams
  , push
  , replace
  ) where

import Prelude

import Data.Argonaut (class DecodeJson, class EncodeJson, Json, JsonDecodeError(..), decodeJson, encodeJson, jsonEmptyObject, (.:), (:=), (~>))
import Data.Either (Either(..), hush)
import Data.Int as Int
import Data.Maybe (Maybe(..), maybe)
import Effect (Effect)
import Foreign (Foreign, unsafeFromForeign, unsafeToForeign)
import Message (GameId, PlayerId)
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
  -- | A player and the page of their games, starting from 0.
  | Profile PlayerId Int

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
    Profile playerId number -> page "Profile" $ "playerId" := playerId ~> "gamesPage" := number ~> jsonEmptyObject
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
      "Profile" -> Profile <$> obj .: "playerId" <*> obj .: "gamesPage"
      other -> Left $ UnexpectedValue $ encodeJson other

-- | Reads the state of a history entry.
fromForeign :: Foreign -> Maybe Route
fromForeign state = hush $ decodeJson (unsafeFromForeign state :: Json)

-- | Reads the parameters of an address. Only games and profiles have them, so
-- | that they can be linked to.
fromParams :: URLSearchParams.URLSearchParams -> Maybe Route
fromParams params = case URLSearchParams.get "game" params, URLSearchParams.get "player" params of
  Just gameId, _ -> Just $ Game gameId
  _, Just playerId -> Just $ Profile playerId $ maybe 0 (max 0 <<< (_ - 1)) $ Int.fromString =<< URLSearchParams.get "page" params
  _, _ -> Nothing

toParams :: Route -> URLSearchParams.URLSearchParams -> URLSearchParams.URLSearchParams
toParams route params =
  let
    others = URLSearchParams.delete "game" $ URLSearchParams.delete "player" $ URLSearchParams.delete "page" params
  in
    case route of
      Game gameId -> URLSearchParams.set "game" gameId others
      Profile playerId number ->
        (if number == 0 then identity else URLSearchParams.set "page" (show $ number + 1))
          $ URLSearchParams.set "player" playerId others
      _ -> others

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
    -- must not add entries. The same goes for clicking a player again.
    alreadyThere = fromParams params == Just route
  unless alreadyThere $ History.pushState (toForeign route) title (toUrl path $ toParams route params) history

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
