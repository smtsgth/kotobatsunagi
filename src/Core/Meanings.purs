-- | 単語の意味。遊びの決まりには使わず、作った単語の説明に使う。
-- |
-- | 判定は読みだけでするので、1つの読みに複数の語がある(「はし」は橋、箸、端)。
-- | ファイルは1行に1語で「読み 書き方:意味/書き方:意味」。意味が分からない語は「読み 書き方/書き方」。
-- | 引用した意味の後には、「@」と出典の印が付く。
-- | 常用漢字表にない漢字と読み方には、引いたときによみを付ける。付け方は Core.Ruby にある。
-- | 約10万行あるので、読み込むときは行に分けるだけにし、1語の分は引いたときに読む。
module Core.Meanings
  ( Entry
  , Glossary(..)
  , Meanings
  , lookup
  , parse
  , shortened
  ) where

import Prelude

import Core.Brief (brief)
import Core.Config (MeaningSource)
import Core.Dictionary (lines, lowerBound)
import Core.Ruby (Rubies, textRuby, wordRuby)
import Data.Array (find, findMap, (!!))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), indexOf, lastIndexOf, split, splitAt, stripPrefix)
import Data.String as String

-- | 文字コード順に並んだ行。並びは tools/meanings.mjs が単語の一覧からそろえる。
-- | briefs は、2行に収まるよう手で短く書き直した説明。list と同じ形で、短くした語だけが並ぶ。
-- | short なら、引いた意味を簡素な説明にする。
newtype Meanings = Meanings { sources :: Array MeaningSource, list :: Array String, briefs :: Array String, rubies :: Rubies, short :: Boolean }

-- | 1つの読みに当たる語の1つ。form は漢字などの書き方、source は引用した意味の出典の名前。
-- | form と meaning には、よみの印が入っていることがある。
type Entry = { form :: String, meaning :: Maybe String, source :: Maybe String }

-- | 意味のファイルの状態。大きいので、遊び始めを待たせないよう後から届く。
data Glossary
  = Loading
  | Unavailable
  | Ready Meanings

-- | 意味のファイルを、読みから引ける形にする。順に、出典、よみを付けるための表、briefs.txt と meanings.txt の中身。
parse :: Array MeaningSource -> Rubies -> String -> String -> Meanings
parse sources rubies briefs text = Meanings { sources, list: lines text, briefs: lines briefs, rubies, short: false }

-- | 今の説明の代わりに、簡素な説明を引くようにする。false なら元に戻す。
shortened :: Boolean -> Glossary -> Glossary
shortened short = case _ of
  Ready (Meanings meanings) -> Ready (Meanings meanings { short = short })
  other -> other

-- | 読みに当たる語。よく使う順に並ぶ。一覧になければ空。
lookup :: Meanings -> String -> Array Entry
lookup (Meanings { sources, list, briefs, rubies, short }) word = map entry (items list)
  where
  key = word <> " "
  -- 「書き方:意味」の並び。区切りの空白はどのかなよりも前に並ぶので、その語の行がちょうど見つかる
  items rows = fromMaybe [] do
    line <- rows !! lowerBound rows key
    split (Pattern "/") <$> stripPrefix (Pattern key) line
  -- 手で短く書き直した説明があればそれを、なければ、今の説明から決まった手順で作る
  shorten form meaning = fromMaybe (brief word meaning) (findMap (stripPrefix (Pattern (form <> ":"))) (items briefs))
  entry source = case indexOf (Pattern ":") source of
    Nothing -> { form: spelled source, meaning: Nothing, source: Nothing }
    Just index ->
      let
        { before: form, after } = splitAt index source
        { meaning, mark } = cited (String.drop 1 after)
      in
        { form: spelled form, meaning: Just (textRuby rubies (if short then shorten form meaning else meaning)), source: _.name <$> (mark >>= \one -> find (eq one <<< _.mark) sources) }
  spelled form = wordRuby rubies form word
  -- 「@」は意味の文には出ない。tools/meanings.mjs が全角に直してある
  cited said = case lastIndexOf (Pattern "@") said of
    Nothing -> { meaning: said, mark: Nothing }
    Just index ->
      let
        { before, after } = splitAt index said
      in
        { meaning: before, mark: Just (String.drop 1 after) }
