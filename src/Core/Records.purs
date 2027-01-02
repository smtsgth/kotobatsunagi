-- | 得点の記録。条件が違う得点を比べないよう、ルールの設定の組み合わせごとに分ける。
module Core.Records
  ( Entry
  , Records
  , best
  , entryOf
  , for
  , insert
  ) where

import Prelude

import Core.Bundled (constants)
import Core.Config (Control(..), Hand(..), Rules, Settings, directionsName, freeLetters, minWordLength)
import Core.State (State)
import Data.Argonaut.Core (caseJsonObject, fromObject, fromString, jsonNull, stringify)
import Data.Argonaut.Encode (encodeJson)
import Data.Array as Array
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Ord.Down (Down(..))
import Data.String.CodePoints as String
import Foreign.Object (Object)
import Foreign.Object as Object

-- | 1回のプレイの記録。words は作った単語の数、longest は最も長い単語。
type Entry = { score :: Int, date :: String, words :: Int, longest :: String }

-- | 設定を JSON にした文字列から、得点の高い順の記録を引く表。
type Records = Object (Array Entry)

-- | 記録を分ける鍵。項目を足したり名前を変えたりすると、保存してある記録に届かなくなる。
-- | 操作によって最短の長さが決まるときは、選んだ値の違いで記録を分けない。
keyOf :: Rules -> Settings -> String
keyOf rules settings = stringify (caseJsonObject jsonNull (fromObject <<< dropShape <<< markSmall <<< markKeep <<< markShift <<< markRotate <<< markDirections <<< markFilled <<< markHand <<< Object.delete "place" <<< markFree) (encodeJson fixed))
  where
  fixed = settings { minWordLength = minWordLength rules settings }
  -- 配られた駒だけを置いていた頃の「補充なし」とは、条件が違うので分ける
  markFree = if freeLetters settings then Object.insert "letters" (fromString "free") else identity
  -- 手持ちを選べるようにする前の記録も、そのときの数の記録として続ける
  markHand =
    if settings.control /= Place || freeLetters settings || settings.place.hand == Drawn constants.before.place.hand then identity
    else Object.insert "hand" (encodeJson settings.place.hand)
  -- 始めに置いてある駒の割合を選べるようにする前の記録も、そのときの割合の記録として続ける
  markFilled =
    if settings.control /= Place || settings.place.filled == constants.before.place.filled then identity
    else Object.insert "filled" (encodeJson settings.place.filled)
  -- 駒を残せるようにする前の記録も、消える記録として続ける
  markKeep = if settings.keep then identity else Object.delete "keep"
  -- ずらすマスを足す前の記録も、ずらすマスのない記録として続ける。置く操作のほかでは使わない
  markShift = if settings.shift && settings.control == Place then identity else Object.delete "shift"
  -- 回すマスも同じ
  markRotate = if settings.rotate && settings.control == Place then identity else Object.delete "rotate"
  -- 向きを選べるようにする前の記録も、縦と横の記録として続ける。なぞる操作では使わない
  markDirections =
    if settings.control == Trace || directionsName settings.directions == constants.before.directions then Object.delete "directions"
    else identity
  -- 小さい「っゃゅょ」の駒がなかった頃の記録も、「なし」の記録として続ける
  markSmall = if settings.small == constants.before.small then Object.delete "small" else identity
  -- 形を選べるようにする前の記録も、長方形の記録として続ける
  dropShape = if settings.shape == Nothing then Object.delete "shape" else identity

-- | その設定の記録。得点の高い順。
for :: Rules -> Settings -> Records -> Array Entry
for rules settings records = fromMaybe [] (Object.lookup (keyOf rules settings) records)

-- | その設定の最高点。
best :: Rules -> Settings -> Records -> Maybe Int
best rules settings records = _.score <$> Array.head (for rules settings records)

-- | 得点の高い順に、決まった数だけ残す。同じ得点なら先の記録を上に置く。
insert :: Rules -> Settings -> Entry -> Records -> Records
insert rules settings entry records = Object.insert (keyOf rules settings) kept records
  where
  kept = Array.take rules.recordCount (Array.sortWith (Down <<< _.score) (Array.snoc (for rules settings records) entry))

-- | 終わった状態から記録を作る。同じ長さなら、先に作った単語を残す。
entryOf :: String -> State -> Entry
entryOf date state =
  { score: state.score, date, words: Array.length state.made, longest: foldl longer "" (map _.word state.made) }
  where
  longer a b = if String.length b > String.length a then b else a
