-- | リポジトリの中のファイルを Node.js で読む。コマンド(Tools)とテストで使う。
-- | ブラウザでは App.Load が同じファイルを通信で読む。
module Tools.Files
  ( readConfig
  , readDictionary
  , readEasy
  , readPublic
  , readSources
  ) where

import Prelude

import Core.Config (Config)
import Core.Config.Parse (Sources, describeError, parseConfig)
import Core.Config.Parse as Parse
import Core.Dictionary (Dictionary)
import Core.Dictionary as Dictionary
import Data.Either (either)
import Data.Set (Set)
import Data.Set as Set
import Data.String (joinWith)
import Effect (Effect)
import Effect.Exception (throw)
import Node.Encoding (Encoding(..))
import Node.FS.Sync (readTextFile)

-- | public/ から見た場所のファイル。
readPublic :: String -> Effect String
readPublic path = readTextFile UTF8 ("public/" <> path)

-- | すべての設定ファイルの、検査していない中身。
readSources :: Effect Sources
readSources = Parse.readSources readPublic

-- | 検査した設定。誤りがあれば、その説明を出して止まる。
readConfig :: Effect Config
readConfig = readSources >>= parseConfig >>> either (throw <<< joinWith "\n" <<< map describeError) pure

-- | 判定に使う単語の一覧。
readDictionary :: Config -> Effect Dictionary
readDictionary { dictionary, tiles } =
  readPublic dictionary.wordList >>= Dictionary.parse tiles >>> either (throw <<< Dictionary.describeError) pure

-- | ヒントと CPU が先に選ぶやさしい語。
readEasy :: Config -> Effect (Set String)
readEasy { dictionary } = Set.fromFoldable <<< Dictionary.lines <$> readPublic dictionary.easyWordList
