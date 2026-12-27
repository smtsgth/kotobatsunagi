-- | SudachiDict の CSV から、判定用の単語の一覧を作る。
-- | 使い方: npm run dict -- <small_lex.csv> <core_lex.csv>
-- |
-- | 普通名詞の読みをひらがなに直し、小さい文字を大きい文字に替え、長さが合い、駒の文字だけで
-- | 書けるものを残す。CSV のどの列を見るかと、除外する語の場所は dict/source.json にある。
module Tools.Dict (main) where

import Prelude

import Core.Config (Config, describeError, parseConfig, readSources)
import Core.Dictionary (normalize)
import Data.Argonaut.Decode (decodeJson, parseJson, printJsonDecodeError)
import Data.Array ((!!))
import Data.Array as Array
import Data.Char (fromCharCode, toCharCode)
import Data.Either (either)
import Data.Foldable (for_)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String (Pattern(..), joinWith, split)
import Data.String.CodePoints as String
import Data.String.CodeUnits as CodeUnits
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception (throw)
import Node.Encoding (Encoding(..))
import Node.FS.Sync (readTextFile, writeTextFile)
import Node.Process (argv)

-- | dict/source.json の中身。column は CSV の列で、左端を 0 と数える。
type Source =
  { exclude :: String
  , category :: { column :: Int, value :: String }
  , kind :: { column :: Int, value :: String }
  , readingColumn :: Int
  }

main :: Effect Unit
main = do
  paths <- Array.drop 2 <$> argv
  when (Array.null paths) (throw "CSV の場所を書いてください")
  config <- readConfig
  source <- readSource
  excluded <- Set.fromFoldable <<< entries <$> readTextFile UTF8 source.exclude
  readings <- traverse (\path -> nounReadings source <$> readTextFile UTF8 path) paths
  let
    found = Set.fromFoldable (Array.mapMaybe (playable config) (join readings))
    words = Set.toUnfoldable (Set.difference found excluded) :: Array String
  writeTextFile UTF8 ("public/" <> config.dictionary.wordList) (joinWith "\n" words <> "\n")
  log (show (Array.length words) <> "語")
  log "tiles.json の weight に使う、文字ごとの出てくる回数:"
  let counts = Map.fromFoldableWith (+) (words >>= letters >>> map (Tuple <@> 1))
  for_ config.tiles.tiles \{ letter } ->
    log ("    { \"letter\": \"" <> letter <> "\", \"weight\": " <> show (fromMaybe 0 (Map.lookup letter counts)) <> " },")

readConfig :: Effect Config
readConfig = do
  sources <- readSources (\path -> readTextFile UTF8 ("public/" <> path))
  either (throw <<< joinWith "\n" <<< map describeError) pure (parseConfig sources)

readSource :: Effect Source
readSource = do
  text <- readTextFile UTF8 path
  either (\problem -> throw (path <> ": " <> printJsonDecodeError problem)) pure (parseJson text >>= decodeJson)
  where
  path = "dict/source.json"

-- | # で始まる行と空行を除く。
entries :: String -> Array String
entries = Array.filter (\line -> line /= "" && String.take 1 line /= "#") <<< split (Pattern "\n")

-- | 普通名詞の行から、読み(カタカナ)を取り出す。
nounReadings :: Source -> String -> Array String
nounReadings source = Array.nub <<< Array.mapMaybe reading <<< split (Pattern "\n")
  where
  reading line =
    let
      fields = split (Pattern ",") line
    in
      if matches fields source.category && matches fields source.kind then fields !! source.readingColumn else Nothing
  matches fields { column, value } = fields !! column == Just value

-- | 文字に分ける。
letters :: String -> Array String
letters = map String.singleton <<< String.toCodePointArray

-- | 駒の文字だけで書け、長さが合う読みを、駒の並びに直す。
playable :: Config -> String -> Maybe String
playable config reading = if fits && known then Just word else Nothing
  where
  word = normalize config.tiles (hiragana reading)
  length = String.length word
  shortest = Array.foldl min config.rules.maxWordLength config.rules.choices.minWordLength
  fits = length >= shortest && length <= config.rules.maxWordLength
  available = Set.fromFoldable (map _.letter config.tiles.tiles)
  known = Array.all (Set.member <@> available) (letters word)

-- | カタカナをひらがなに直す。文字コードでは、カタカナはひらがなの 0x60 後ろに同じ順で並ぶ。
hiragana :: String -> String
hiragana = CodeUnits.fromCharArray <<< map convert <<< CodeUnits.toCharArray
  where
  convert char
    | char >= 'ァ' && char <= 'ヶ' = fromMaybe char (fromCharCode (toCharCode char - 0x60))
    | otherwise = char
