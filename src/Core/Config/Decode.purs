-- | JSON を、項目の場所を覚えながら読むための小さな部品。
-- |
-- | 標準のデコーダーは、どのファイルのどの項目が誤っているかを日本語で伝えられないので、
-- | 小さなものを用意した。部品を組み合わせて使う。例:
-- |
-- |     key "tiles" (array tile) at json   -- 「tiles」という一覧の、それぞれを tile で読む
-- |
-- | 誤りは「rules.json の score.exponent: 整数を書いてください」の形で出る。
module Core.Config.Decode
  ( ConfigError(..)
  , Decoder
  , Location
  , Problem(..)
  , -- | 名前の一覧(RowList)を、先頭から1つずつ減らしながら読む。
    class Strings
  , array
  , atLeast
  , boolean
  , check
  , child
  , describeError
  , distinct
  , int
  , key
  , letters
  , nullable
  , number
  , object
  , oneLetter
  , parseFile
  , satisfying
  , string
  , strings
  , stringsOf
  , within
  ) where

import Prelude

import Data.Argonaut.Core (Json, toArray, toBoolean, toNumber, toObject, toString)
import Data.Argonaut.Core as Json
import Data.Argonaut.Parser (jsonParser)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Int as Int
import Data.Maybe (Maybe(..), maybe)
import Data.String.CodePoints as String
import Data.Symbol (class IsSymbol, reflectSymbol)
import Data.TraversableWithIndex (traverseWithIndex)
import Foreign.Object (Object)
import Foreign.Object as Object
import Prim.Row (class Cons, class Lacks) as Row
import Prim.RowList (class RowToList, Cons, Nil, RowList)
import Record as Record
import Type.Proxy (Proxy(..))

-- | 今読んでいる場所。field は「defaults.board」のように、外側から「.」でつなぐ。
type Location = { file :: String, field :: String }

data Problem
  = InvalidJson String
  -- | 項目がない
  | Absent
  -- | 型が違う。書いてほしい型の名前を持つ
  | WrongType String
  -- | 型は合っているが、値が決まりに合わない。決まりの説明を持つ
  | OutOfRange String

derive instance Eq Problem

data ConfigError = ConfigError Location Problem

derive instance Eq ConfigError

instance Show ConfigError where
  show = describeError

-- | 画面に出す説明。
describeError :: ConfigError -> String
describeError (ConfigError { file, field } problem) =
  file <> (if field == "" then "" else " の " <> field) <> ": " <> case problem of
    InvalidJson message -> "JSON として読めません(" <> message <> ")"
    Absent -> "項目がありません"
    WrongType expected -> expected <> "を書いてください"
    OutOfRange rule -> rule

-- | 場所と JSON を受け取り、値か誤りを返す関数。
type Decoder a = Location -> Json -> Either ConfigError a

-- | ファイルの中身を JSON として読み、decoder に渡す。
parseFile :: forall a. String -> Decoder a -> String -> Either ConfigError a
parseFile file decoder source = case jsonParser source of
  Left message -> Left (ConfigError at (InvalidJson message))
  Right json -> decoder at json
  where
  at = { file, field: "" }

-- | 1段内側の場所。
child :: Location -> String -> Location
child at name = at { field = if at.field == "" then name else at.field <> "." <> name }

-- | 条件に合わなければ、その場所の誤りにする。
check :: Boolean -> Location -> String -> Either ConfigError Unit
check ok at rule = if ok then Right unit else Left (ConfigError at (OutOfRange rule))

-- | 型が合わなければ「expected を書いてください」という誤りにする。
expect :: forall a. String -> (Json -> Maybe a) -> Decoder a
expect expected read at json = maybe (Left (ConfigError at (WrongType expected))) Right (read json)

-- | { } の中身。
object :: Decoder (Object Json)
object = expect "{ } で囲んだ項目" toObject

-- | 決まった名前の項目。なければ誤りにする。
key :: forall a. String -> Decoder a -> Decoder a
key name decoder at json = do
  fields <- object at json
  case Object.lookup name fields of
    Nothing -> Left (ConfigError (child at name) Absent)
    Just value -> decoder (child at name) value

-- | 読んだ値が条件に合わなければ、rule を説明とする誤りにする。
satisfying :: forall a. (a -> Boolean) -> String -> Decoder a -> Decoder a
satisfying ok rule decoder at json = do
  value <- decoder at json
  check (ok value) at rule
  pure value

string :: Decoder String
string = expect "文字列" toString

boolean :: Decoder Boolean
boolean = expect "true か false " toBoolean

number :: Decoder Number
number = expect "数" toNumber

-- | 小数は受け付けない。
int :: Decoder Int
int = expect "整数" (toNumber >=> Int.fromNumber)

-- | low 以上の整数。
atLeast :: Int -> Decoder Int
atLeast low = satisfying (_ >= low) (show low <> "以上にしてください") int

-- | low 以上 high 以下の整数。
within :: Int -> Int -> Decoder Int
within low high = satisfying (between low high) (show low <> "以上" <> show high <> "以下にしてください") int

-- | null と書いてもよい項目。項目そのものは省けない。
nullable :: forall a. Decoder a -> Decoder (Maybe a)
nullable decoder at json
  | Json.isNull json = Right Nothing
  | otherwise = Just <$> decoder at json

-- | 1つ以上並んだ一覧。
array :: forall a. Decoder a -> Decoder (Array a)
array decoder at json = do
  items <- expect "[ ] で囲んだ一覧" toArray at json
  check (not (Array.null items)) at "1つ以上書いてください"
  traverseWithIndex (\index -> decoder (child at (show (index + 1) <> "番目"))) items

-- | ちょうど1文字の文字列。
oneLetter :: Decoder String
oneLetter = satisfying (\value -> String.length value == 1) "1文字にしてください" string

-- | 文字列を1文字ずつに分ける。内部で2つに割れる漢字も、1文字として扱う。
letters :: String -> Array String
letters = map String.singleton <<< String.toCodePointArray

-- | 保存した id で選び直せるよう、一覧の中で id が重ならないことを確かめる。
distinct :: forall r. Location -> Array { id :: String | r } -> Either ConfigError Unit
distinct at options = check (Array.length (Array.nub ids) == Array.length ids) at "同じ id が2回以上あります"
  where
  ids = map _.id options

-- | 文字列だけの項目を、型に書いた名前どおりに読む。
-- | 100を超える文言を1つずつ書き並べなくて済むよう、型の情報からコンパイラーに組み立てさせる。
strings :: forall list row. RowToList row list => Strings list row => Decoder (Record row)
strings = stringsOf (Proxy :: Proxy list)

class Strings (list :: RowList Type) (row :: Row Type) | list -> row where
  stringsOf :: Proxy list -> Decoder (Record row)

instance Strings Nil () where
  stringsOf _ _ _ = Right {}

instance
  ( IsSymbol name
  , Strings rest others
  , Row.Cons name String others row
  , Row.Lacks name others
  ) =>
  Strings (Cons name String rest) row where
  stringsOf _ at json = do
    value <- key (reflectSymbol name) string at json
    others <- stringsOf (Proxy :: Proxy rest) at json
    pure (Record.insert name value others)
    where
    name = Proxy :: Proxy name
