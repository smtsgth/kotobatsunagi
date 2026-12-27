-- | リポジトリの中のファイルを Node.js で読む。コマンド(Tools)とテストで使う。
-- | ブラウザでは App.Load が同じファイルを通信で読む。
module Tools.Files
  ( readConfig
  , readPublic
  , readSources
  ) where

import Prelude

import Core.Config (Config, Sources, describeError, parseConfig)
import Core.Config as Config
import Data.Either (either)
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
readSources = Config.readSources readPublic

-- | 検査した設定。誤りがあれば、その説明を出して止まる。
readConfig :: Effect Config
readConfig = readSources >>= parseConfig >>> either (throw <<< joinWith "\n" <<< map describeError) pure
