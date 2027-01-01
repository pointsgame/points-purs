module HistoryBar
  ( historyBar
  ) where

import Prelude

import Data.Int (fromString, toNumber)
import Data.Maybe (fromMaybe)
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.HTML.Properties.ARIA as HPA
import Html (cls)
import Translations (Translations)

-- | Shows which move is on the board and allows to choose another one. The last
-- | parameter is what else can be done with the shown position.
historyBar :: forall w i. Translations -> { move :: Int, total :: Int } -> (Int -> i) -> Array (HH.HTML w i) -> HH.HTML w i
historyBar i18n { move, total } onShow actions =
  let
    -- A disabled button would keep the focus and swallow the arrow keys, so
    -- it's only marked as such.
    button target icon label =
      HH.button
        [ cls "btn btn-small history-button"
        , HP.type_ HP.ButtonButton
        , HP.title label
        , HPA.label label
        , HPA.disabled $ show $ target == move
        , HE.onClick $ const $ onShow target
        ]
        [ HH.text icon ]
  in
    HH.div
      [ cls $ "history-bar" <> if move < total then " is-browsing" else "" ]
      $
        [ button 0 "«" i18n.firstPosition
        , button (max 0 $ move - 1) "‹" i18n.previousMove
        , HH.input
            -- The value is limited by the range, so it has to be the last one.
            [ HP.type_ HP.InputRange
            , cls "history-slider"
            , HPA.label i18n.shownMove
            , HP.min 0.0
            , HP.max $ toNumber total
            , HP.value $ show move
            , HE.onValueInput $ onShow <<< fromMaybe move <<< fromString
            ]
        , HH.span [ cls "history-count" ] [ HH.text $ show move <> " / " <> show total ]
        , button (min total $ move + 1) "›" i18n.nextMove
        , button total "»" i18n.latestMove
        ]
          <> actions
