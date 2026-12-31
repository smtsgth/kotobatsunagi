-- | App と Play の両方で使う、画面の部品。
module UI.Panel
  ( attr
  , button
  , choice
  , choiceWith
  , classes
  , dialog
  , failure
  , given
  , howTo
  , level
  , levelWith
  , only
  , picker
  , question
  ) where

import Prelude

import Core.Config (Amount(..), Control(..), Directions(..), Rules, Settings, Text, fits, freeLetters, minWordLength)
import Core.Bundled (fill, messages)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..))
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import UI.Text (Cell, figure)
import Web.HTML.Event.EventTypes as EventTypes

-- | HTML の属性。Halogen に用意がないものに使う。
attr :: forall r i. String -> String -> HP.IProp r i
attr name = HP.attr (HH.AttrName name)

-- | CSS のクラス。
classes :: forall r i. Array String -> HP.IProp (class :: String | r) i
classes = HP.classes <<< map H.ClassName

-- | 条件に合うときだけ付けるクラス。classes の一覧に <> でつなぐ。
given :: Boolean -> String -> Array String
given ok name = if ok then [ name ] else []

-- | 押すと action を起こすボタン。id は CSS と画面のテストで使う。
button :: forall slots action. String -> action -> String -> HH.HTML slots action
button id action label = HH.button [ HP.id id, HE.onClick (const action) ] [ HH.text label ]

-- | 画面を覆って出す枠。hides は、後ろの盤面を見えなくするとき。
dialog :: forall slots action. Boolean -> Array (HH.HTML slots action) -> HH.HTML slots action
dialog hides content =
  HH.div [ classes ([ "cover" ] <> given hides "opaque") ]
    [ HH.div [ classes [ "panel" ], attr "role" "dialog" ] content ]

-- | データを読めず、ゲームを始められない理由。
-- | text.json も読めていないかもしれないので、見出しはビルドで中に入れたものを使う。
failure :: forall slots action. Array String -> HH.HTML slots action
failure problems = HH.div [ HP.id "failure", attr "role" "alert" ]
  [ HH.h1_ [ HH.text messages.heading ]
  , HH.ul_ (map (\problem -> HH.li_ [ HH.text problem ]) problems)
  ]

-- | 条件に合うときだけ出す部品。
only :: forall slots action. Boolean -> HH.HTML slots action -> HH.HTML slots action
only ok content = if ok then content else HH.text ""

-- | はいといいえで答える確認。dialog の中に入れる。
question :: forall slots action. Text -> String -> action -> action -> Array (HH.HTML slots action)
question text words yes no =
  [ HH.p_ [ HH.text words ], HH.footer_ [ button "yes" yes text.yes, button "no" no text.no ] ]

-- | 1つだけ選ぶ項目。選択肢の見た目は look が作り、kind は style.css での種類になる。
-- | enabled が選べる値を決め、note はその理由など、下に添える文。
picker
  :: forall a slots action
   . Eq a
  => { name :: String
     , label :: String
     , kind :: String
     , options :: Array a
     , current :: Maybe a
     , choose :: a -> action
     , enabled :: a -> Boolean
     , note :: String
     , look :: a -> Array (HH.HTML slots action)
     }
  -> HH.HTML slots action
picker { name, label, kind, options, current, choose, enabled, note, look } =
  HH.fieldset [ HP.id name, classes [ kind ] ]
    ( [ HH.legend_ [ HH.text label ] ] <> map option options <>
        if note == "" then [] else [ HH.p [ classes [ "small" ] ] [ HH.text note ] ]
    )
  where
  option value = HH.label_ $
    [ HH.input
        [ HP.type_ HP.InputRadio
        , HP.name name
        , HP.checked (current == Just value)
        , HP.disabled (not (enabled value))
        , HE.onChange (const (choose value))
        ]
    ] <> look value

-- | 言葉で選ぶ項目。
type Choice a action =
  { name :: String
  , label :: String
  , options :: Array a
  , describe :: a -> String
  , current :: a
  , choose :: a -> action
  }

-- | どの値も選べ、添える文もないとき。
choice :: forall a slots action. Eq a => Choice a action -> HH.HTML slots action
choice = choiceWith { enabled: const true, note: "" }

-- | 選べない値や、添える文があるとき。
choiceWith :: forall a slots action. Eq a => { enabled :: a -> Boolean, note :: String } -> Choice a action -> HH.HTML slots action
choiceWith { enabled, note } { name, label, options, describe, current, choose } = picker
  { name, label, kind: "words", options, current: Just current, choose, enabled, note, look: \value -> [ HH.span_ [ HH.text (describe value) ] ] }

-- | least から top まで、1つずつ選ぶつまみ。done は、つまみを離したときにすること。
type Level action =
  { name :: String, label :: String, least :: Int, top :: Int, current :: Int, choose :: Int -> action, done :: Maybe action }

-- | 1つずつ選び、値をそのまま見せるとき。
level :: forall slots action. Level action -> HH.HTML slots action
level options = levelWith { step: 1, shown: show options.current, note: "" } options

-- | step ごとに選ぶとき。shown は今の値の見せ方、note は下に添える文(なければ空)。
levelWith :: forall slots action. { step :: Int, shown :: String, note :: String } -> Level action -> HH.HTML slots action
levelWith { step, shown, note } { name, label, least, top, current, choose, done } =
  HH.label [ classes [ "level" ] ]
    [ HH.span_ [ HH.text label ]
    , HH.span [ attr "aria-hidden" "true" ] [ HH.text shown ]
    , HH.input
        [ HP.type_ HP.InputRange
        , HP.id name
        , HP.min (Int.toNumber least)
        , HP.max (Int.toNumber top)
        , HP.step (HP.Step (Int.toNumber step))
        , HP.value (show current)
        , attr "aria-valuetext" shown
        , HE.onValueInput (choose <<< fromMaybe current <<< Int.fromString)
        , HE.handler' EventTypes.change (const done)
        ]
    , only (note /= "") (HH.small_ [ HH.text note ])
    ]

-- | 選んでいる操作の遊び方。
howTo :: forall slots action. Text -> Rules -> Settings -> Array (HH.HTML slots action)
howTo text rules settings =
  [ HH.h2_ [ HH.text text.howTo ] ] <> steps <> warping <> panning <> [ paragraph text.howToZoom, paragraph (if settings.small then text.howToSmall else text.howToNoSmall), paragraph ending ]
  where
  -- 操作ごとの説明と図
  steps = case settings.control of
    Trace -> [ paragraph text.howToTrace, change text.figureTraceBefore text.figureTraceAfter ] <> falling
    Swap -> [ paragraph (withLength text.howToSwap), paragraph text.howToTogether, change text.figureSwapBefore text.figureSwapAfter ] <> falling
    Place | freeLetters settings -> [ paragraph (withLength text.howToWrite), paragraph text.howToTogether, change text.figurePlaceBefore text.figurePlaceAfter ]
    Place -> [ paragraph (withLength text.howToPlace), paragraph text.howToTogether, change text.figurePlaceBefore text.figurePlaceAfter, paragraph (if settings.refill == Limited 0 then text.howToHandOnly else text.howToHand) ]

  warping
    | settings.control /= Place = []
    | otherwise =
        (if settings.shift then [ paragraph text.howToShift ] else [])
          <> if settings.rotate then [ paragraph text.howToRotate ] else []

  -- 初期値の大きさなら、どの画面にも収まる
  panning =
    if fits rules.defaults.board { size: settings.board, missing: [] } then []
    else [ paragraph (if settings.control == Place then text.howToPanPlace else text.howToPan) ]

  falling =
    if settings.keep then [ paragraph text.howToKeepTrace ] else [ paragraph text.howToFall, change text.figureFallBefore text.figureFallAfter ]
  ending = if freeLetters settings then text.howToEndWrite else if settings.control == Place then text.howToEndPlace else text.howToEnd
  withLength template = fill template
    [ Tuple "count" (show (minWordLength rules settings))
    , Tuple "directions" case settings.directions of
        Straight -> text.howToStraight
        Diagonal -> text.howToDiagonal
        AllWays -> text.howToAll
    , Tuple "result" (if settings.keep then text.howToKeep else text.howToVanish)
    ]
  paragraph words = HH.p_ [ HH.text words ]

  -- 変わる前と後を並べた図。読み上げでは意味が伝わらないので、文だけを読ませる
  change before after =
    HH.div [ classes [ "figure" ], attr "aria-hidden" "true" ]
      [ grid before, HH.span_ [ HH.text "→" ], grid after ]
  grid source = HH.div_ (map (HH.div_ <<< map cell) (figure source))

  cell :: Cell -> HH.HTML slots action
  cell { letter, marked } =
    HH.i [ classes (given (letter == Nothing) "gap" <> given marked "marked") ]
      [ HH.text (fromMaybe "" letter) ]
