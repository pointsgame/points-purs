-- | Building blocks shared by the pages.
module Html
  ( card
  , cls
  , fieldGroup
  , inputRow
  , page
  , row
  , segmented
  ) where

import Prelude

import Data.Newtype (wrap)
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties.ARIA as HPA
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP

-- | Space separated CSS classes.
cls :: forall r i. String -> HH.IProp (class :: String | r) i
cls = HP.class_ <<< wrap

-- | A scrollable page which is shown instead of the field.
page :: forall w i. Array (HH.HTML w i) -> HH.HTML w i
page = HH.div [ cls "page" ]

card :: forall w i. String -> String -> Array (HH.HTML w i) -> HH.HTML w i
card classes title children =
  HH.section [ cls $ "card " <> classes ] $ [ HH.h2_ [ HH.text title ] ] <> children

-- | A titled group of rows.
fieldGroup :: forall w i. String -> Array (HH.HTML w i) -> HH.HTML w i
fieldGroup title rows =
  HH.fieldset [ cls "field-group" ] $ [ HH.legend_ [ HH.text title ] ] <> rows

-- | A row with a label for the control with the given id.
row :: forall w i. String -> String -> Array (HH.HTML w i) -> HH.HTML w i
row id label controls =
  HH.div
    [ cls "row" ]
    [ HH.label [ HP.for id ] [ HH.text label ]
    , HH.div [ cls "row-controls" ] controls
    ]

-- | A row with a single control. Clicking anywhere on the row focuses it.
inputRow :: forall w i. String -> HH.HTML w i -> HH.HTML w i
inputRow label control =
  HH.label [ cls "row" ] [ HH.span_ [ HH.text label ], control ]

-- | A choice between a few options which are all visible. The first parameter is
-- | a unique name, the second one describes the choice, the third one disables it.
segmented :: forall w i a. Eq a => String -> String -> Boolean -> Array { value :: a, text :: String } -> a -> (a -> i) -> HH.HTML w i
segmented name label disabled options selected onSelect =
  HH.div [ cls "segmented", HPA.role "radiogroup", HPA.label label ] $ options <#> \{ value, text } ->
    HH.label_
      [ HH.input
          [ HP.type_ HP.InputRadio
          , HP.name name
          , HP.checked $ value == selected
          , HP.disabled disabled
          , HE.onChange $ const $ onSelect value
          ]
      , HH.span_ [ HH.text text ]
      ]
