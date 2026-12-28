-- | 判定に使う単語の一覧。
-- |
-- | 約10万語あるので、読み込みを軽くするため、木や表を作らずに並べ替え済みの配列を二分探索する。
-- | 探す計算は1手ごとに何千回も使うので、Dictionary.js に書いて速くしてある。
-- | 小さい文字は、一覧を作る時点(Tools.Dict)で大きい文字に直してある。
module Core.Dictionary
  ( Dictionary
  , DictionaryError(..)
  , contains
  , describeError
  , hasPrefix
  , lines
  , lowerBound
  , normalize
  , only
  , parse
  , words
  ) where

import Prelude

import Core.Bundled (fill, messages)
import Core.Config (Tiles, letters)
import Data.Array ((!!))
import Data.Array as Array
import Data.Either (Either(..))
import Data.Function.Uncurried (Fn2, runFn2)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String (Pattern(..), joinWith, split, stripPrefix)
import Data.Tuple (Tuple(..))
import Foreign.Object as Object

-- | 文字コード順に並び、重複がないことを parse が確かめた一覧。
newtype Dictionary = Dictionary (Array String)

foreign import lowerBoundImpl :: Fn2 (Array String) String Int

foreign import firstDescent :: Array String -> Int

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
words (Dictionary list) = list

-- | 条件に合う単語だけの一覧。条件には、一覧の中の位置と単語を渡す。並び順は変わらない。
only :: (Int -> String -> Boolean) -> Dictionary -> Dictionary
only keep (Dictionary list) =
  Dictionary (Array.catMaybes (Array.mapWithIndex (\index word -> if keep index word then Just word else Nothing) list))

-- | 小さい文字を、対応表に従って大きい文字に直す。
normalize :: Tiles -> String -> String
normalize { enlarge } word = joinWith "" (map large (letters word))
  where
  large letter = fromMaybe letter (Object.lookup letter enlarge)

-- | 1行に1つずつ書いたファイルを、空行を除いて分ける。
lines :: String -> Array String
lines = Array.filter (_ /= "") <<< split (Pattern "\n")

-- | 1行1語の一覧を読む。二分探索が誤らないよう、並び順も確かめる。
parse :: Tiles -> String -> Either DictionaryError Dictionary
parse tiles source =
  if Array.null list then Left Empty
  else if descent >= 0 then Left (OutOfOrder (descent + 1))
  else if not suspicious then Right (Dictionary list)
  else maybe (Right (Dictionary list)) (Left <<< UnknownLetter <<< (_ + 1)) (Array.findIndex unknown list)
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
contains (Dictionary list) word = maybe false (_ == word) (list !! lowerBound list word)

-- | word で始まる語があるか。word そのものも含む。
hasPrefix :: Dictionary -> String -> Boolean
hasPrefix (Dictionary list) word =
  isJust (list !! lowerBound list word >>= stripPrefix (Pattern word))
