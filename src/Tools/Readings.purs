-- | SudachiDict の CSV から、名詞の読みを取り出す。小さい「っゃゅょ」と大きい「つやゆよ」を区別する。
-- | 意味の一覧を作る tools/meanings.mjs でも同じ読みを使うので、決め方は tools/readings.mjs にある。
module Tools.Readings
  ( Source
  , nounReadings
  , readSource
  ) where

import Prelude

import Core.Config (Tiles)
import Data.Argonaut.Decode (decodeJson, parseJson, printJsonDecodeError)
import Data.Either (either)
import Data.Function.Uncurried (Fn3, runFn3)
import Effect (Effect)
import Effect.Exception (throw)
import Foreign.Object (Object)
import Node.Encoding (Encoding(..))
import Node.FS.Sync (readTextFile)

-- | dict/source.json の中身。column は CSV の列で、左端を 0 と数える。
-- | readings は、辞書の読みの代わりに使う読み(カタカナ)を、見出しごとに書いたもの。
type Source =
  { exclude :: String
  , category :: { column :: Int, value :: String }
  , kind :: { column :: Int, value :: String }
  , formColumn :: Int
  , readingColumn :: Int
  , normalFormColumn :: Int
  , readings :: Object String
  }

-- | dict/source.json を読む。
readSource :: Effect Source
readSource = do
  text <- readTextFile UTF8 path
  either (\problem -> throw (path <> ": " <> printJsonDecodeError problem)) pure (parseJson text >>= decodeJson)
  where
  path = "dict/source.json"

-- | 普通名詞の読みを、ひらがなで並べる。駒にない小さい文字は、大きい文字に直してある。同じ読みが重なることもある。
-- | すべての行を見比べて決めるので、CSV の中身は1度に渡す。
nounReadings :: Source -> Tiles -> Array String -> Array String
nounReadings = runFn3 nounReadingsImpl

-- | nounReadings の計算。
foreign import nounReadingsImpl :: Fn3 Source Tiles (Array String) (Array String)
