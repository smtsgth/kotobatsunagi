-- | 判定に使う単語の一覧。
-- |
-- | 約10万語あるので、読み込むときは並べ替え済みの配列のまま持つ。探すための木(Tree)は、初めて探すときに作る。
-- | 探す計算は1手ごとに何万回も使うので、Dictionary.js に書いて速くしてある。
-- | 小さい「っゃゅょ」は、大きい「つやゆよ」と区別する。駒にないほかの小さい文字(ぁぃぅぇぉゎ)は、
-- | 一覧を作る時点(Tools.Dict)で大きい文字に直してある。
module Core.Dictionary
  ( Dictionary
  , DictionaryError(..)
  , Tree
  , contains
  , describeError
  , hasPrefix
  , hasSmall
  , letterCount
  , lines
  , lowerBound
  , only
  , parse
  , places
  , prime
  , tree
  , withoutSmall
  , words
  ) where

import Prelude

import Core.Bundled (fill, messages)
import Core.Config (Tiles, letters)
import Data.Array ((!!))
import Data.Array as Array
import Data.Either (Either(..))
import Data.Function.Uncurried (Fn2, mkFn2, runFn2)
import Data.Maybe (Maybe(..), maybe)
import Data.String as String
import Data.String (Pattern(..), split)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Foreign.Object as Object

-- | 文字コード順に並び、重複がないことを parse が確かめた一覧。
data Dictionary = Dictionary (Array String) Tree

-- | 1文字進むごとに枝分かれする、単語の木。Core.Words の探索が、単語の続きを1文字ずつたどるのに使う。
foreign import data Tree :: Type

-- | 並べ替え済みの一覧から木を作る。実際に作るのは、初めて探すとき。
foreign import treeOf :: Array String -> Tree

-- | 木に、その語があるか。
foreign import containsImpl :: Fn2 Tree String Boolean

-- | 木に、その文字で始まる語があるか。
foreign import hasPrefixImpl :: Fn2 Tree String Boolean

-- | 位置と語を渡した条件に合うものだけを残す。
foreign import onlyImpl :: Fn2 (Fn2 Int String Boolean) (Array String) (Array String)

-- | 語の文字数。Data.String.CodePoints の length と同じ数を、文字に分けずに数える。
foreign import letterCount :: String -> Int

-- | 二分探索で、その語以上になる最初の位置を探す。
foreign import lowerBoundImpl :: Fn2 (Array String) String Int

-- | 前の行が次の行以上になる最初の位置。正しく並んでいれば -1。
foreign import firstDescent :: Array String -> Int

-- | 文字列に出てくる文字を、重複なしで並べる。
foreign import distinctUnits :: String -> Array String

-- | 数は、一覧の何行目かを表す。
data DictionaryError
  = Empty
  | OutOfOrder Int
  | UnknownLetter Int

derive instance Eq DictionaryError

instance Show DictionaryError where
  show = describeError

-- | 画面とコンソールに出す説明。
describeError :: DictionaryError -> String
describeError = case _ of
  Empty -> messages.noWords
  OutOfOrder line -> at messages.outOfOrder line
  UnknownLetter line -> at messages.unknownLetter line
  where
  at message line = fill message [ Tuple "line" (show line) ]

-- | すべての単語。
words :: Dictionary -> Array String
words (Dictionary list _) = list

-- | 単語の木。
tree :: Dictionary -> Tree
tree (Dictionary _ found) = found

-- | 木を今のうちに作っておく。木は初めて探すときに作るので、そのときに待たせたくない場合に使う。
prime :: Dictionary -> Effect Unit
prime = primeImpl <<< tree

foreign import primeImpl :: Tree -> Effect Unit

-- | 並べ替え済みの一覧から作る。
listed :: Array String -> Dictionary
listed list = Dictionary list (treeOf list)

-- | 条件に合う単語だけの一覧。条件には、一覧の中の位置と単語を渡す。並び順は変わらない。
only :: (Int -> String -> Boolean) -> Dictionary -> Dictionary
only keep (Dictionary list _) = listed (runFn2 onlyImpl (mkFn2 keep) list)

-- | 渡した語が、一覧の中のどこにあるか。一覧にない語は飛ばす。
places :: Dictionary -> Array String -> Array Int
places (Dictionary list _) = Array.mapMaybe \word ->
  let
    index = lowerBound list word
  in
    if list !! index == Just word then Just index else Nothing

-- | 小さい「っゃゅょ」を使う語か。
hasSmall :: Tiles -> String -> Boolean
hasSmall { small } = \word -> Array.any (\letter -> String.contains letter word) patterns
  where
  patterns = map Pattern (Object.keys small)

-- | 小さい「っゃゅょ」を使わない語だけの一覧。その駒を出さない設定で使う。
withoutSmall :: Tiles -> Dictionary -> Dictionary
withoutSmall tiles = only \_ word -> not (smallIn word)
  where
  smallIn = hasSmall tiles

-- | 1行に1つずつ書いたファイルを、空行を除いて分ける。
lines :: String -> Array String
lines = Array.filter (_ /= "") <<< split (Pattern "\n")

-- | 1行1語の一覧を読む。二分探索が誤らないよう、並び順も確かめる。
parse :: Tiles -> String -> Either DictionaryError Dictionary
parse tiles source =
  if Array.null list then Left Empty
  else if descent >= 0 then Left (OutOfOrder (descent + 1))
  else if not suspicious then Right (listed list)
  else maybe (Right (listed list)) (Left <<< UnknownLetter <<< (_ + 1)) (Array.findIndex unknown list)
  where
  list = lines source
  -- 前の行が次の行以上なら、並び順の誤りか重複
  descent = firstDescent list
  -- 1語ずつ調べるのは遅いので、先に全体に出てくる文字を調べ、知らない文字があるときだけ、その行を探す
  suspicious = Array.any (\letter -> letter /= "\n" && not (Object.member letter known)) (distinctUnits source)
  known = Object.fromFoldable (map (\tile -> Tuple tile.letter unit) tiles.tiles)
  unknown word = Array.any (\letter -> not (Object.member letter known)) (letters word)

-- | 一覧の中で word 以上になる最初の位置。
lowerBound :: Array String -> String -> Int
lowerBound list word = runFn2 lowerBoundImpl list word

-- | 一覧にある単語か。
contains :: Dictionary -> String -> Boolean
contains = runFn2 containsImpl <<< tree

-- | word で始まる語があるか。word そのものも含む。
hasPrefix :: Dictionary -> String -> Boolean
hasPrefix = runFn2 hasPrefixImpl <<< tree
