-- | The languages of the interface.
module Language
  ( Language
  , browserLanguage
  , languages
  , name
  , setDocumentLanguage
  , translations
  ) where

import Prelude

import Data.Argonaut (class DecodeJson, class EncodeJson, JsonDecodeError(..), decodeJson, encodeJson)
import Data.Array as Array
import Data.Either (note)
import Data.Maybe (Maybe, fromMaybe)
import Data.String as String
import Effect (Effect)
import Translations (Translations)
import Translations.Be (be)
import Translations.En (en)
import Translations.Pl (pl)
import Translations.Ru (ru)
import Translations.Uk (uk)

data Language = English | Belarusian | Polish | Russian | Ukrainian

derive instance Eq Language

instance EncodeJson Language where
  encodeJson = encodeJson <<< locale

instance DecodeJson Language where
  decodeJson json = decodeJson json >>= \str -> note (UnexpectedValue json) $ fromLocale str

-- The preferred ones go first.
foreign import browserLocales :: Effect (Array String)
foreign import setDocumentLocale :: String -> Effect Unit

languages :: Array Language
languages = [ English, Belarusian, Polish, Russian, Ukrainian ]

translations :: Language -> Translations
translations = case _ of
  English -> en
  Belarusian -> be
  Polish -> pl
  Russian -> ru
  Ukrainian -> uk

-- | The name of the language in the language itself.
name :: Language -> String
name = case _ of
  English -> "English"
  Belarusian -> "Беларуская"
  Polish -> "Polski"
  Russian -> "Русский"
  Ukrainian -> "Українська"

locale :: Language -> String
locale = _.locale <<< translations

-- | The region doesn't matter.
fromLocale :: String -> Maybe Language
fromLocale tag = Array.find (\language -> Array.head (String.split (String.Pattern "-") tag) == pure (locale language)) languages

-- | The supported language which the user prefers according to the browser.
browserLanguage :: Effect Language
browserLanguage = fromMaybe English <<< Array.findMap fromLocale <$> browserLocales

-- | Screen readers and the browser need to know the language of the page.
setDocumentLanguage :: Language -> Effect Unit
setDocumentLanguage = setDocumentLocale <<< locale
