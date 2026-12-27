-- | 判定に使う単語の一覧。
-- |
-- | 約10万語あるので、読み込みを軽くするため、木や表を作らずに並べ替え済みの配列を二分探索する。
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
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String (Pattern(..), joinWith, split, stripPrefix)
import Data.Tuple (Tuple(..))
import Foreign.Object as Object

-- | 文字コード順に並び、重複がないことを parse が確かめた一覧。
newtype Dictionary = Dictionary (Array String)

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
  case Array.findIndex identity outOfOrder, Array.findIndex unknown list of
    _, _ | Array.null list -> Left Empty
    Just index, _ -> Left (OutOfOrder (index + 2))
    _, Just index -> Left (UnknownLetter (index + 1))
    _, _ -> Right (Dictionary list)
  where
  list = lines source
  -- 前の行が次の行以上なら、並び順の誤りか重複。1つ目の組は1行目と2行目なので、行番号は2を足す
  outOfOrder = Array.zipWith (>=) list (Array.drop 1 list)
  known = Object.fromFoldable (map (\tile -> Tuple tile.letter unit) tiles.tiles)
  unknown word = Array.any (\letter -> not (Object.member letter known)) (letters word)

-- | 一覧の中で word 以上になる最初の位置。
lowerBound :: Array String -> String -> Int
lowerBound list word = go 0 (Array.length list)
  where
  go low high
    | low >= high = low
    | otherwise =
        let
          middle = (low + high) / 2
        in
          if maybe false (_ < word) (list !! middle) then go (middle + 1) high
          else go low middle

-- | 一覧にある単語か。
contains :: Dictionary -> String -> Boolean
contains (Dictionary list) word = list !! lowerBound list word == Just word

-- | word で始まる語があるか。word そのものも含む。
hasPrefix :: Dictionary -> String -> Boolean
hasPrefix (Dictionary list) word =
  isJust (list !! lowerBound list word >>= stripPrefix (Pattern word))
