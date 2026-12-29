-- | SudachiDict の CSV から、判定用の単語の一覧を作る。
-- | 使い方: npm run dict -- <small_lex.csv> <core_lex.csv>
-- |
-- | 普通名詞の読み(Tools.Readings)のうち、長さが合い、駒の文字だけで書けるものを残す。
-- | CSV のどの列を見るかと、除外する語の場所は dict/source.json にある。
module Tools.Dict (main) where

import Prelude

import Core.Config (Config, letters)
import Core.Dictionary (hasSmall, lines)
import Data.Array as Array
import Data.Foldable (for_)
import Data.Map as Map
import Data.Maybe (fromMaybe)
import Data.Set as Set
import Data.String (joinWith)
import Data.String.CodePoints as String
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception (throw)
import Node.Encoding (Encoding(..))
import Node.FS.Sync (readTextFile, writeTextFile)
import Node.Process (argv)
import Tools.Files (readConfig)
import Tools.Readings (nounReadings, readSource)

-- | 一覧を書き出し、語の数と、駒の出やすさの元になる文字の数を示す。
main :: Effect Unit
main = do
  paths <- Array.drop 2 <$> argv
  when (Array.null paths) (throw "CSV の場所を書いてください")
  config <- readConfig
  source <- readSource
  excluded <- Set.fromFoldable <<< entries <$> readTextFile UTF8 source.exclude
  readings <- nounReadings source config.tiles <$> traverse (readTextFile UTF8) paths
  let
    found = Set.fromFoldable (Array.filter (playable config) readings)
    words = Set.toUnfoldable (Set.difference found excluded) :: Array String
  writeTextFile UTF8 ("public/" <> config.dictionary.wordList) (joinWith "\n" words <> "\n")
  log (show (Array.length words) <> "語")
  log "tiles.json の weight と plain に使う、文字ごとの出てくる回数:"
  let
    countIn list = Map.fromFoldableWith (+) (list >>= letters >>> map (Tuple <@> 1))
    counts = countIn words
    -- 小さい「っゃゅょ」を使わないときに作れる語だけの回数
    plain = countIn (Array.filter (not <<< hasSmall config.tiles) words)
    count letter = show <<< fromMaybe 0 <<< Map.lookup letter
  for_ config.tiles.tiles \{ letter } ->
    log ("    { \"letter\": \"" <> letter <> "\", \"weight\": " <> count letter counts <> ", \"plain\": " <> count letter plain <> " },")

-- | # で始まる行と空行を除く。
entries :: String -> Array String
entries = Array.filter (\line -> String.take 1 line /= "#") <<< lines

-- | 駒の文字だけで書け、長さが合う読みか。
playable :: Config -> String -> Boolean
playable config = \word -> fits (String.length word) && Array.all (Set.member <@> available) (letters word)
  where
  shortest = Array.foldl min config.rules.maxWordLength config.rules.choices.minWordLength
  fits length = length >= shortest && length <= config.rules.maxWordLength
  available = Set.fromFoldable (map _.letter config.tiles.tiles)
