-- | 単語の意味。遊びの決まりには使わず、作った単語の説明に使う。
-- |
-- | 判定は読みだけでするので、1つの読みに複数の語がある(「はし」は橋、箸、端)。
-- | ファイルは1行に1語で「読み 書き方:意味/書き方:意味」。意味が分からない語は「読み 書き方/書き方」。
-- | 約10万行あるので、読み込むときは行に分けるだけにし、1語の分は引いたときに読む。
module Core.Meanings
  ( Entry
  , Glossary(..)
  , Meanings
  , lookup
  , parse
  ) where

import Prelude

import Core.Dictionary (lines, lowerBound)
import Data.Array ((!!))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), indexOf, split, splitAt, stripPrefix)
import Data.String as String

-- | 文字コード順に並んだ行。並びは tools/meanings.mjs が単語の一覧からそろえる。
newtype Meanings = Meanings (Array String)

-- | 1つの読みに当たる語の1つ。form は漢字などの書き方。
type Entry = { form :: String, meaning :: Maybe String }

-- | 意味のファイルの状態。大きいので、遊び始めを待たせないよう後から届く。
data Glossary
  = Loading
  | Unavailable
  | Ready Meanings

-- | meanings.txt の中身を、読みから引ける形にする。
parse :: String -> Meanings
parse = Meanings <<< lines

-- | 読みに当たる語。よく使う順に並ぶ。一覧になければ空。
lookup :: Meanings -> String -> Array Entry
lookup (Meanings list) word = fromMaybe [] do
  -- 区切りの空白はどのかなよりも前に並ぶので、その語の行がちょうど見つかる
  line <- list !! lowerBound list key
  map entry <<< split (Pattern "/") <$> stripPrefix (Pattern key) line
  where
  key = word <> " "
  entry source = case indexOf (Pattern ":") source of
    Nothing -> { form: source, meaning: Nothing }
    Just index ->
      let
        { before, after } = splitAt index source
      in
        { form: before, meaning: Just (String.drop 1 after) }
