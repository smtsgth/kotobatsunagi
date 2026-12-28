-- | タイトルに重ねて出す、「対戦の設定」と、CPU 1人分の「考え方」の中身。
-- | 選ぶと何が起きるかは、呼び出した側(UI.App)が関数で渡す。
module UI.Versus
  ( mindPanel
  , named
  , versusPanel
  ) where

import Prelude

import Core.Bundled (fill)
import Core.Config (Text)
import Core.Versus (Kind(..), Param, Seat, Versus, VersusInfo, adjust, enough, presetOf, valuesOf)
import Data.Array as Array
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (trim)
import Data.Tuple (Tuple(..))
import Foreign.Object as Object
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import UI.Panel (attr, button, choice, classes, given, levelWith, only)
import UI.Text (nameText, timeLimitText)

-- | 名前のない席に、番号の名前を付ける。
named :: Text -> Versus -> Versus
named text versus = versus { seats = Array.mapWithIndex (\index seat -> seat { name = nameOf text index seat }) versus.seats }

-- | 席の名前。空白だけなら、番号の名前にする。
nameOf :: Text -> Int -> Seat -> String
nameOf text index seat = if trim seat.name == "" then numbered text.seatUnnamed index else trim seat.name

-- | 文言の {number} を席の番号に置き換える。index は 0 から、番号は 1 から数える。
numbered :: String -> Int -> String
numbered template index = fill template [ Tuple "number" (show (index + 1)) ]

-- | 席、始める順、パス、1手の時間、目標の点。
versusPanel
  :: forall slots action
   . { text :: Text
     , info :: VersusInfo
     , versus :: Versus
     , summary :: String
     , choose :: Versus -> action
     -- 何番目の席の CPU の考え方を開くか
     , openMind :: Int -> action
     , start :: action
     , close :: action
     }
  -> Array (HH.HTML slots action)
versusPanel { text, info, versus, summary, choose, openMind, start, close } =
  [ HH.h2_ [ HH.text text.versusHeading ]
  , HH.p [ classes [ "small" ] ] [ HH.text summary ]
  ]
    <> Array.mapWithIndex seatRow versus.seats
    <>
      [ choice
          { name: "order"
          , label: text.order
          , options: [ false, true ]
          , describe: if _ then text.orderShuffled else text.orderSeats
          , current: versus.shuffled
          , choose: \shuffled -> choose versus { shuffled = shuffled }
          }
      , choice
          { name: "passing"
          , label: text.pass
          , options: [ true, false ]
          , describe: if _ then text.passingOn else text.passingOff
          , current: versus.passing
          , choose: \passing -> choose versus { passing = passing }
          }
      , choice
          { name: "turn-time"
          , label: text.turnTime
          , options: info.choices.turnSeconds
          , describe: timeLimitText text
          , current: versus.turnSeconds
          , choose: \seconds -> choose versus { turnSeconds = seconds }
          }
      , choice
          { name: "goal"
          , label: text.goal
          , options: info.choices.goal
          , describe: maybe text.goalNone \points -> fill text.goalPoints [ Tuple "points" (show points) ]
          , current: versus.goal
          , choose: \goal -> choose versus { goal = goal }
          }
      , HH.p [ classes [ "small" ] ] [ HH.text (text.howToVersus <> if versus.passing then text.howToPass else text.howToNoPass) ]
      , only (not (enough versus)) (HH.p [ attr "role" "status" ] [ HH.text text.versusFew ])
      , HH.footer_
          [ HH.button [ HP.id "start-versus", HP.disabled (not (enough versus)), classes (given (not (enough versus)) "spent"), HE.onClick (const start) ]
              [ HH.text text.versusStart ]
          , button "close" close text.close
          ]
      ]
  where
  seatRow index seat = HH.div [ HP.id ("seat-" <> show (index + 1)), classes [ "seat" ] ] $
    [ choice
        { name: "kind-" <> show (index + 1)
        , label: numbered text.seat index
        , options: [ Human, Cpu, Vacant ]
        , describe: case _ of
            Vacant -> text.seatVacant
            Human -> text.seatHuman
            Cpu -> text.seatCpu
        , current: seat.kind
        , choose: \kind -> change index seat { kind = kind }
        }
    ]
      <> (if seat.kind == Vacant then [] else [ nameInput index seat ])
      <> if seat.kind == Cpu then [ button ("mind-" <> show (index + 1)) (openMind index) (characterText seat) ] else []

  nameInput index seat = HH.input
    [ HP.type_ HP.InputText
    , attr "aria-label" (numbered text.seat index <> " " <> text.seatName)
    , attr "maxlength" (show info.nameLength)
    , HP.placeholder (numbered text.seatUnnamed index)
    , HP.value seat.name
    , HE.onValueInput \name -> change index seat { name = name }
    ]

  change index seat = choose versus { seats = fromMaybe versus.seats (Array.updateAt index seat versus.seats) }

  -- 「性格 ふつう(変更2)」
  characterText seat = text.mindPreset <> " " <> case Object.size seat.changed, maybe "" _.name (presetOf info seat) of
    0, name -> name
    count, name -> fill text.mindChanged [ Tuple "preset" name, Tuple "count" (show count) ]

-- | CPU の性格と、思考の項目ごとのつまみ。
mindPanel
  :: forall slots action
   . { text :: Text, info :: VersusInfo, index :: Int, seat :: Seat, choose :: Seat -> action, close :: action }
  -> Array (HH.HTML slots action)
mindPanel { text, info, index, seat, choose, close } =
  [ HH.h2_ [ HH.text (nameText text.mindHeading (nameOf text index seat)) ]
  , choice
      { name: "preset"
      , label: text.mindPreset
      , options: map _.id info.presets
      , describe: \id -> maybe id _.name (Array.find (\one -> one.id == id) info.presets)
      , current: maybe "" _.id preset
      , choose: \id -> choose seat { preset = id, changed = Object.empty }
      }
  , HH.p [ HP.id "preset-note", classes [ "small" ] ] [ HH.text (maybe "" _.note preset) ]
  , HH.h3_ [ HH.text text.mind ]
  ]
    <> map group info.groups
    <>
      [ HH.footer_ [ button "reset-mind" (choose seat { changed = Object.empty }) text.mindReset, button "close-mind" close text.mindDone ] ]
  where
  preset = presetOf info seat
  values = valuesOf info seat

  group { id, name, params } = HH.details [ HP.id ("group-" <> id) ]
    ( [ HH.summary_
          [ HH.text case Array.length (Array.filter (\param -> Object.member param.id seat.changed) params) of
              0 -> name
              count -> fill text.mindChanged [ Tuple "preset" name, Tuple "count" (show count) ]
          ]
      ] <> map slider params
    )

  slider :: Param -> HH.HTML slots action
  slider param = levelWith
    { step: param.step, shown: scaled param current <> param.unit, note: param.note }
    { name: "param-" <> param.id
    , label: param.name
    , least: param.min
    , top: param.max
    , current
    , choose: \value -> choose (adjust info param.id value seat)
    , done: Nothing
    }
    where
    current = fromMaybe param.min (Object.lookup param.id values)

-- | つまみの値を、画面に出す単位に直す。割り切れるときは小数を付けない。
scaled :: Param -> Int -> String
scaled { scale } value
  | value `mod` scale == 0 = show (value / scale)
  | otherwise = show (Int.toNumber value / Int.toNumber scale)
