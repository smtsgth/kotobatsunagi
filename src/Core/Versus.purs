-- | 対戦の設定(versus.json)の型と読み込み。
-- |
-- | 参加者の並び、対戦の決まり、CPU の思考の項目と性格を扱う。進み方は Core.Match、考え方は Core.Cpu にある。
module Core.Versus
  ( Group
  , Kind(..)
  , Limits
  , Param
  , Preset
  , Seat
  , Thought
  , Versus
  , VersusInfo
  , adjust
  , enough
  , offered
  , parseVersus
  , playing
  , presetOf
  , thoughtOf
  , valuesOf
  ) where

import Prelude

import Control.Alt ((<|>))
import Core.Bundled (fill, messages)
import Core.Config.Decode (ConfigError(..), Decoder, Problem(..), array, atLeast, boolean, check, child, distinct, int, key, nullable, object, oneOf, parseFile, string)
import Data.Argonaut.Core (toObject)
import Data.Argonaut.Decode (class DecodeJson, JsonDecodeError(..), decodeJson)
import Data.Argonaut.Encode (class EncodeJson, encodeJson)
import Data.Array as Array
import Data.Either (Either(..), hush, note)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), maybe)
import Data.TraversableWithIndex (forWithIndex, traverseWithIndex)
import Data.Tuple (Tuple(..))
import Foreign.Object (Object)
import Foreign.Object as Object

-- | 席に着くもの。
data Kind = Vacant | Human | Cpu

derive instance Eq Kind

instance Show Kind where
  show = kindName

instance EncodeJson Kind where
  encodeJson = encodeJson <<< kindName

instance DecodeJson Kind where
  decodeJson json = decodeJson json >>= kindNamed >>> note (UnexpectedValue json)

-- | 席に着くもののすべて。
kinds :: Array Kind
kinds = [ Vacant, Human, Cpu ]

-- | 設定ファイルと保存で使う名前。
kindName :: Kind -> String
kindName = case _ of
  Vacant -> "none"
  Human -> "human"
  Cpu -> "cpu"

-- | 名前から選ぶ。知らない名前なら Nothing。
kindNamed :: String -> Maybe Kind
kindNamed name = Array.find (\kind -> kindName kind == name) kinds

-- | 1つの席。preset は CPU の性格の id、changed は、そこから変えた思考の項目だけを持つ。
-- | 人や空席にしても CPU の設定は残し、戻したときにそのまま使う。
type Seat = { kind :: Kind, name :: String, preset :: String, changed :: Object Int }

-- | 遊ぶ人が選ぶ対戦の設定。盤面や操作は、1人で遊ぶときと同じ「ルールの設定」を使う。
type Versus =
  { seats :: Array Seat
  -- | 始める順を、席の順ではなくくじで決めるか
  , shuffled :: Boolean
  -- | 打てる手があるのに、打たずに次の人に回せるか
  , passing :: Boolean
  -- | 1手にかけられる時間。過ぎると、passing に関係なく次の人に回る
  , turnSeconds :: Maybe Int
  -- | 先にこの得点に届いた人がいれば、そこで終わる
  , goal :: Maybe Int
  }

-- | CPU の思考の、すべての項目。意味は versus.json の note と README にある。
-- | 項目を足すときは、ここ、versus.json の groups と presets、使う所(Core.Cpu)を直す。
type Thought =
  -- 語彙
  { vocabulary :: Int
  , easyWords :: Int
  , shortest :: Int
  , longest :: Int
  -- 気づき
  , sight :: Int
  , miss :: Int
  , longMiss :: Int
  , fatigue :: Int
  -- 先読み
  , breadth :: Int
  , depth :: Int
  , endDepth :: Int
  -- 好み
  , points :: Int
  , length :: Int
  , combo :: Int
  , rare :: Int
  , low :: Int
  , center :: Int
  , build :: Int
  -- 駆け引き
  , guard :: Int
  , plan :: Int
  , leader :: Int
  , chase :: Int
  , protect :: Int
  , mercy :: Int
  -- むら
  , whim :: Int
  , slip :: Int
  -- 時間
  , think :: Int
  , sway :: Int
  , hurry :: Int
  }

-- | 思考の1項目の、つまみの範囲と説明。画面には scale で割った値に unit を付けて出す。
type Param =
  { id :: String
  , name :: String
  , note :: String
  , min :: Int
  , max :: Int
  , step :: Int
  , scale :: Int
  , unit :: String
  }

-- | 画面でまとめて開く、思考の項目の分類。
type Group = { id :: String, name :: String, params :: Array Param }

-- | CPU の性格。すべての項目の値を持つ。
type Preset = { id :: String, name :: String, note :: String, values :: Object Int }

-- | CPU の計算の限り。広い盤面や遅い端末でも、待たせすぎないようにする。
-- |
-- | - budgetMs: 1手の計算の上限
-- | - sliceMs: 画面を止めずに、続けて計算する長さ
-- | - surveySpots: 見渡すマスの数の上限
-- | - replySpots: 先読みで調べるマスの数の上限
-- | - budgetShare: 残り時間のうち計算に使うのは、この数で割った分まで
-- | - pauseShare: 残り時間のうち考えて見せるのは、この数で割った分まで
-- | - hurryShare: 残り時間が、始めの時間をこの数で割った分を切ったら急ぐ
-- | - closingTurns: 好きな文字を置ける数が、全員のこの手数分以下になったら終盤とみなす
-- | - plainLength: この文字数までの単語は、長さのために見落とすことがない
type Limits =
  { budgetMs :: Int
  , sliceMs :: Int
  , surveySpots :: Int
  , replySpots :: Int
  , budgetShare :: Int
  , pauseShare :: Int
  , hurryShare :: Int
  , closingTurns :: Int
  , plainLength :: Int
  }

-- | versus.json の中身。
type VersusInfo =
  { defaults :: Versus
  , choices :: { turnSeconds :: Array (Maybe Int), goal :: Array (Maybe Int) }
  -- | 名前の最長の文字数
  , nameLength :: Int
  , limits :: Limits
  -- | CPU がなぞる様子を見せるときの、1文字当たりの時間と、置く駒や入れ替える駒を見せる時間
  , showMs :: { letter :: Int, choice :: Int }
  , groups :: Array Group
  , presets :: Array Preset
  }

-- ------------------------------------------------------------- 選んだものを調べる

-- | 空席を除いた席。
playing :: Versus -> Array Seat
playing versus = Array.filter (\seat -> seat.kind /= Vacant) versus.seats

-- | 対戦を始められるか。1人では始められない。
enough :: Versus -> Boolean
enough versus = Array.length (playing versus) >= 2

-- | 保存してあった設定が、今の設定ファイルでも使えるか。
offered :: VersusInfo -> Versus -> Boolean
offered { defaults, choices } versus =
  Array.length versus.seats == Array.length defaults.seats
    && Array.elem versus.turnSeconds choices.turnSeconds
    && Array.elem versus.goal choices.goal

-- | 席の CPU の性格。一覧からなくなっていれば先頭のもの。
presetOf :: VersusInfo -> Seat -> Maybe Preset
presetOf { presets } seat = Array.find (\preset -> preset.id == seat.preset) presets <|> Array.head presets

-- | 性格の値に、変えた項目を重ねたもの。範囲の外や、今はない項目の値は使わない。
valuesOf :: VersusInfo -> Seat -> Object Int
valuesOf info seat = Object.union (Object.filterWithKey usable seat.changed) (maybe Object.empty _.values (presetOf info seat))
  where
  usable id value = Array.any (\param -> param.id == id && inRange param value) (info.groups >>= _.params)

-- | 席の CPU の考え方。人と空席は Nothing。
-- | 項目がそろっていることは parseVersus が確かめるので、CPU なら必ず値がある。
thoughtOf :: VersusInfo -> Seat -> Maybe Thought
thoughtOf info seat = case seat.kind of
  Cpu -> thoughtFrom (valuesOf info seat)
  _ -> Nothing

-- | 1項目を変える。性格と同じ値に戻したら、変えていないことにする。
adjust :: VersusInfo -> String -> Int -> Seat -> Seat
adjust info id value seat
  | (presetOf info seat >>= _.values >>> Object.lookup id) == Just value = seat { changed = Object.delete id seat.changed }
  | otherwise = seat { changed = Object.insert id value seat.changed }

-- | 項目名と値の組から作る。型にある項目が1つでも足りなければ Nothing。
thoughtFrom :: Object Int -> Maybe Thought
thoughtFrom = hush <<< decodeJson <<< encodeJson

-- | つまみで選べる範囲の値か。
inRange :: Param -> Int -> Boolean
inRange param value = value >= param.min && value <= param.max

-- ------------------------------------------------------------------ 読み込み

-- | versus.json を読む。どの性格にも、すべての項目が範囲内の値で書いてあることを確かめる。
parseVersus :: String -> String -> Either ConfigError VersusInfo
parseVersus file = parseFile file \at json -> do
  groups <- key "groups" (array group) at json
  let params = groups >>= _.params
  distinct (child at "groups") params
  presets <- key "presets" (array (preset params)) at json
  distinct (child at "presets") presets
  choices <- key "choices" choicesOf at json
  defaults <- key "defaults" versusOf at json
  for_ defaults.seats \seat ->
    check (Array.any (\one -> one.id == seat.preset) presets) (child (child at "defaults") "seats") messages.unknownPreset
  check (enough defaults) (child (child at "defaults") "seats") messages.fewSeats
  check (Array.elem defaults.turnSeconds choices.turnSeconds) (child (child at "defaults") "turnSeconds") messages.notInChoices
  check (Array.elem defaults.goal choices.goal) (child (child at "defaults") "goal") messages.notInChoices
  nameLength <- key "nameLength" (atLeast 1) at json
  limits <- key "limits" limitsOf at json
  showMs <- key "showMs" showOf at json
  pure { defaults, choices, nameLength, limits, showMs, groups, presets }
  where
  group at json = do
    id <- key "id" string at json
    name <- key "name" string at json
    params <- key "params" (array param) at json
    pure { id, name, params }

  param at json = do
    id <- key "id" string at json
    name <- key "name" string at json
    note' <- key "note" string at json
    low <- key "min" int at json
    high <- key "max" (atLeast (low + 1)) at json
    step <- key "step" (atLeast 1) at json
    scale <- key "scale" (atLeast 1) at json
    unit' <- key "unit" string at json
    pure { id, name, note: note', min: low, max: high, step, scale, unit: unit' }

  preset params at json = do
    id <- key "id" string at json
    name <- key "name" string at json
    note' <- key "note" string at json
    values <- key "values" (valuesFor params) at json
    pure { id, name, note: note', values }

  valuesFor params at json = do
    values <- object at json >>= traverseWithIndex (\id -> int (child at id))
    void $ forWithIndex values \id value -> case Array.find (\one -> one.id == id) params of
      Nothing -> Left (ConfigError (child at id) (OutOfRange messages.unknownParam))
      Just one -> check (inRange one value) (child at id)
        (fill messages.within [ Tuple "low" (show one.min), Tuple "high" (show one.max) ])
    for_ params \{ id } -> when (not (Object.member id values)) (Left (ConfigError (child at id) Absent))
    -- 型(Thought)にある項目と、つまみのある項目が同じか
    check ((thoughtFrom values >>= encodeJson >>> toObject >>> map Object.size) == Just (Array.length params)) at messages.wrongParams
    pure values

  choicesOf at json = do
    turnSeconds <- key "turnSeconds" (array (nullable (atLeast 1))) at json
    goal <- key "goal" (array (nullable (atLeast 1))) at json
    pure { turnSeconds, goal }

  versusOf at json = do
    seats <- key "seats" (array seatOf) at json
    shuffled <- key "shuffled" boolean at json
    passing <- key "passing" boolean at json
    turnSeconds <- key "turnSeconds" (nullable (atLeast 1)) at json
    goal <- key "goal" (nullable (atLeast 1)) at json
    pure { seats, shuffled, passing, turnSeconds, goal }

  seatOf at json = do
    kind <- key "kind" kindOf at json
    name <- key "name" string at json
    preset' <- key "preset" string at json
    pure { kind, name, preset: preset', changed: Object.empty }

  kindOf :: Decoder Kind
  kindOf at json = string at json >>= kindNamed >>> note (ConfigError at (OutOfRange (oneOf (map kindName kinds))))

  limitsOf at json = do
    budgetMs <- key "budgetMs" (atLeast 1) at json
    sliceMs <- key "sliceMs" (atLeast 1) at json
    surveySpots <- key "surveySpots" (atLeast 1) at json
    replySpots <- key "replySpots" (atLeast 1) at json
    budgetShare <- key "budgetShare" (atLeast 1) at json
    pauseShare <- key "pauseShare" (atLeast 1) at json
    hurryShare <- key "hurryShare" (atLeast 1) at json
    closingTurns <- key "closingTurns" (atLeast 0) at json
    plainLength <- key "plainLength" (atLeast 0) at json
    pure { budgetMs, sliceMs, surveySpots, replySpots, budgetShare, pauseShare, hurryShare, closingTurns, plainLength }

  showOf at json = do
    letter <- key "letter" (atLeast 0) at json
    choice <- key "choice" (atLeast 0) at json
    pure { letter, choice }
