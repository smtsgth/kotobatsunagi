-- | リポジトリの中のファイルを Node.js で読む。コマンド(Tools)とテストで使う。
-- | ブラウザでは App.Load が同じファイルを通信で読む。
module Tools.Files
  ( Settings
  , readConfig
  , readControl
  , readDictionary
  , readEasy
  , readPublic
  , readSettings
  , readSources
  ) where

import Prelude

import Core.Config (Config, Control, controlNamed)
import Core.Config.Parse (Sources, describeError, parseConfig)
import Core.Config.Parse as Parse
import Core.Dictionary (Dictionary)
import Core.Dictionary as Dictionary
import Data.Argonaut.Decode (decodeJson, parseJson, printJsonDecodeError)
import Data.Array as Array
import Data.Either (either)
import Data.Maybe (maybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String (joinWith)
import Effect (Effect)
import Effect.Exception (throw)
import Node.Encoding (Encoding(..))
import Node.FS.Sync (readTextFile)

-- | tools/settings.json のうち、自動プレイのコマンドが使う項目。
-- |
-- | - simulate: 回数と最初の種を書かないときの値と、終わらない遊び方を打ち切る手数(moveLimit)。
-- |   盤面をすべて使い切る手数より、十分に大きくする
-- | - versus: 回数と補充の数を書かないときの値
type Settings =
  { simulate :: { count :: Int, firstSeed :: Int, moveLimit :: Int }
  , versus :: { count :: Int, refill :: Int }
  }

-- | コマンドの初期値を読む。
readSettings :: Effect Settings
readSettings = do
  text <- readTextFile UTF8 path
  either (\problem -> throw (path <> ": " <> printJsonDecodeError problem)) pure (parseJson text >>= decodeJson)
  where
  path = "tools/settings.json"

-- | コマンドの最初の引数を、操作として読む。書き間違いなら、使える名前を伝えて止まる。
readControl :: Array String -> Effect Control
readControl args = maybe (throw "操作(trace、swap、place)を書いてください") pure (Array.head args >>= controlNamed)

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
