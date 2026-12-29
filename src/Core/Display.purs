-- | プレイ画面の、どの表示をどこに、何行で、どれだけの間出すか。型と display.json の読み込み。
-- |
-- | 遊ぶ人が「設定」で選ぶ。見た目だけのもので、遊びの決まりには関わらない。
-- | 並べ方と大きさの計算は style.css、時間が来たら消す処理は UI.Play にある。
module Core.Display
  ( Display
  , DisplayInfo
  , Part
  , PartChoices
  , Parts
  , Place(..)
  , Span
  , fromTenths
  , inMs
  , parseDisplay
  , placeName
  , tenths
  , usable
  ) where

import Prelude

import Core.Bundled (fill, messages)
import Core.Config.Decode (ConfigError(..), Decoder, Problem(..), array, atLeast, check, child, key, nullable, number, oneOf, parseFile, satisfying, string)
import Data.Argonaut.Decode (class DecodeJson, JsonDecodeError(..), decodeJson)
import Data.Argonaut.Encode (class EncodeJson, encodeJson)
import Data.Array as Array
import Data.Either (Either, note)
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))

-- | 表示を置く所。上から Top、得点の段、Above、盤面、Below、ボタン、Bottom の順に並ぶ。
-- |
-- | - Auto: 操作に合わせて決める。好きな文字を置くときだけ盤面の下、ほかは盤面の上。meaning だけで使う
-- | - Header: 得点と同じ段の右側。counts だけで使う
-- | - Top: 画面のいちばん上
-- | - Above: 盤面のすぐ上
-- | - Below: 盤面のすぐ下
-- | - Bottom: 画面のいちばん下
data Place = Auto | Header | Top | Above | Below | Bottom

derive instance Eq Place

instance Show Place where
  show = placeName

instance EncodeJson Place where
  encodeJson = encodeJson <<< placeName

instance DecodeJson Place where
  decodeJson json = decodeJson json >>= placeNamed >>> note (UnexpectedValue json)

-- | すべての置く所。
places :: Array Place
places = [ Auto, Header, Top, Above, Below, Bottom ]

-- | 設定ファイル、保存、CSS のクラスで使う名前。
placeName :: Place -> String
placeName = case _ of
  Auto -> "auto"
  Header -> "header"
  Top -> "top"
  Above -> "above"
  Below -> "below"
  Bottom -> "bottom"

-- | 名前から選ぶ。知らない名前なら Nothing。
placeNamed :: String -> Maybe Place
placeNamed name = Array.find (\place -> placeName place == name) places

-- | 1つの表示の出し方。
type Part =
  { place :: Place
  -- | 行の数。Nothing は、操作や駒の数に合わせて決める
  , rows :: Maybe Int
  -- | 出しておく時間(秒)。Nothing は、次のものに替わるまで。意味が欄に収まらないときは、1画面ずつの時間
  , seconds :: Maybe Number
  }

-- | 1つの表示で選べるもの。1つしかない項目や、seconds が Nothing の表示時間は、「設定」に出さない。
type PartChoices = { place :: Array Place, rows :: Array (Maybe Int), seconds :: Maybe Span }

-- | 選べる時間の範囲(秒)。この間を0.1秒ずつ選ぶ。usual は、時間を決めるほうを選んだときの、始めの値。
type Span = { least :: Number, most :: Number, usual :: Number }

-- | 出し方を選べる、4つの表示のそれぞれに a を持つ。
type Parts a =
  -- | つなげた語の数と、補充の残り
  { counts :: a
  -- | 手持ちの駒
  , hand :: a
  -- | 作った単語とその得点。番の人やヒントの文も、同じ欄に出る
  , score :: a
  -- | 作った単語の意味。つないでいる途中の文字も、同じ欄に出る
  , meaning :: a
  }

-- | 選んだ出し方。
type Display = Parts Part

-- | display.json の中身。
type DisplayInfo = { defaults :: Display, choices :: Parts PartChoices }

-- | 保存してあった出し方のうち、今も選べるもの。選択肢からなくなった表示だけ、初期値に戻す。
usable :: DisplayInfo -> Display -> Display
usable { defaults, choices } display =
  { counts: pick _.counts
  , hand: pick _.hand
  , score: pick _.score
  , meaning: pick _.meaning
  }
  where
  pick :: (forall a. Parts a -> a) -> Part
  pick part = if offers (part choices) (part display) then part display else part defaults

-- | どの項目も、選択肢にあるか。
offers :: PartChoices -> Part -> Boolean
offers choices { place, rows, seconds } =
  Array.elem place choices.place && Array.elem rows choices.rows && lasting
  where
  lasting = case seconds, choices.seconds of
    Nothing, _ -> true
    Just _, Nothing -> false
    Just time, Just { least, most } -> between least most time

-- | 秒を、0.1秒を1とする整数に直す。つまみは整数で動かす。
tenths :: Number -> Int
tenths seconds = Int.round (seconds * 10.0)

-- | 0.1秒を1とする整数を、秒に直す。
fromTenths :: Int -> Number
fromTenths count = Int.toNumber count / 10.0

-- | 秒をミリ秒に直す。
inMs :: Number -> Int
inMs seconds = Int.round (seconds * 1000.0)

-- | display.json を読む。初期値が選択肢にあることも確かめる。
parseDisplay :: String -> String -> Either ConfigError DisplayInfo
parseDisplay file = parseFile file \at json -> do
  choices <- key "choices" (parts choicesOf) at json
  defaults <- key "defaults" (parts partOf) at json
  let
    listed :: String -> PartChoices -> Part -> Either ConfigError Unit
    listed name options part = check (offers options part) (child (child at "defaults") name) messages.notInChoices
  listed "counts" choices.counts defaults.counts
  listed "hand" choices.hand defaults.hand
  listed "score" choices.score defaults.score
  listed "meaning" choices.meaning defaults.meaning
  pure { defaults, choices }
  where
  -- Header と Auto は、それで意味の通る表示だけに書ける
  parts :: forall a. (Array Place -> Decoder a) -> Decoder (Parts a)
  parts one at json = do
    counts <- key "counts" (one ([ Header ] <> anywhere)) at json
    hand <- key "hand" (one anywhere) at json
    score <- key "score" (one anywhere) at json
    meaning <- key "meaning" (one ([ Auto ] <> anywhere)) at json
    pure { counts, hand, score, meaning }
  anywhere = [ Top, Above, Below, Bottom ]

  choicesOf :: Array Place -> Decoder PartChoices
  choicesOf known at json = do
    place <- key "place" (array (placeOf known)) at json
    rows <- key "rows" (array (nullable (atLeast 1))) at json
    seconds <- key "seconds" (nullable span) at json
    pure { place, rows, seconds }

  span :: Decoder Span
  span at json = do
    least <- key "least" time at json
    most <- key "most" (satisfying (_ >= least) (fill messages.atLeast [ Tuple "low" (show least) ]) number) at json
    usual <- key "usual" (satisfying (between least most) (fill messages.within [ Tuple "low" (show least), Tuple "high" (show most) ]) number) at json
    pure { least, most, usual }

  time :: Decoder Number
  time = satisfying (_ > 0.0) messages.positive number

  partOf :: Array Place -> Decoder Part
  partOf known at json = do
    place <- key "place" (placeOf known) at json
    rows <- key "rows" (nullable (atLeast 1)) at json
    seconds <- key "seconds" (nullable time) at json
    pure { place, rows, seconds }

  placeOf :: Array Place -> Decoder Place
  placeOf known at json = string at json >>= (\name -> Array.find (\place -> placeName place == name) known) >>>
    note (ConfigError at (OutOfRange (oneOf (map placeName known))))
