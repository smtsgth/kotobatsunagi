-- | 端末のブラウザ内(localStorage)への保存。保存できない環境でも、遊べなくなることはない。
-- |
-- | 保存する名前と、値の JSON の形を変えると、それまでの保存は読めなくなる。
module App.Storage
  ( Kept
  , Saved
  , Slot
  , decode
  , encode
  , game
  , load
  , loadAll
  , prefs
  , records
  , remove
  , save
  ) where

import Prelude

import App.Prefs (Prefs)
import Core.Bundled (constants)
import Core.Config (Settings)
import Core.Records (Records)
import Core.Match (Match)
import Core.State (State)
import Data.Argonaut.Core (Json, caseJsonObject, fromObject, stringify)
import Data.Argonaut.Decode (class DecodeJson, decodeJson, parseJson)
import Data.Argonaut.Encode (class EncodeJson, encodeJson)
import Data.Either (either, hush)
import Data.Foldable (foldr)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Exception (try)
import Foreign.Object as Object
import Web.HTML (window)
import Web.HTML.Window (localStorage)
import Web.Storage.Storage as Storage

-- | 保存する場所の名前と、そこに入る値の型。upgrade は、前の版が書いた形を今の形に直す。
newtype Slot :: Type -> Type
newtype Slot a = Slot { name :: String, upgrade :: Json -> Json }

-- | 途中のプレイ。始めたときのルールの設定も一緒に残す。match は対戦の様子で、1人のプレイでは Nothing。
type Saved = { settings :: Settings, state :: State, match :: Maybe Match }

-- 名前は src/constants.json にある。題名を付ける前からのもので、保存を引き継ぐために変えない

-- | 「設定」と、最後に選んだルールの設定。
prefs :: Slot Prefs
prefs = Slot { name: constants.storage.prefs, upgrade: withAdded <<< withAdopted <<< withVersus [ "versus" ] }

-- | 得点の記録。設定の組み合わせを鍵にするので、足した項目は keyOf(Core.Records)が扱う。
records :: Slot Records
records = Slot { name: constants.storage.records, upgrade: identity }

-- | 途中のプレイ。始めたときの遊び方のまま続けるので、足した設定には足す前の値を補う。
game :: Slot Saved
game = Slot { name: constants.storage.game, upgrade: withAdded <<< withJoined <<< withMarks <<< withVersus [ "match", "versus" ] }

-- | 後から足したルールの設定がない保存に、足す前の値を補う。
-- | filling が補うのは path の先の1段だけなので、「置く」だけの設定(place)の中は、続けてもう1度補う。
-- | こうしておくと、place はあっても、その中の新しい項目がない保存も読める。
withAdded :: Json -> Json
withAdded = filling [ "settings", "place" ] (encodeJson constants.before.place) <<< filling [ "settings" ] (encodeJson constants.before)

-- | 単語になった駒を覚える前の保存では、どの駒もまだ単語になっていないものとして続ける。
withJoined :: Json -> Json
withJoined = filling [ "state" ] (encodeJson { joined: [] :: Array Int })

-- | 仕掛けのマスがなかった頃の保存は、仕掛けのないプレイとして続ける。
withMarks :: Json -> Json
withMarks = filling [ "state" ] (encodeJson { marks: [] :: Array Int })

-- | 次に始めるプレイから新しい遊び方になる設定は、足す前の値ではなく、その値を補う。
withAdopted :: Json -> Json
withAdopted = filling [ "settings" ] (encodeJson constants.adopted)

-- | 後から足した対戦の設定がない保存に、足す前の値を補う。path は、対戦の設定がある所。
withVersus :: Array String -> Json -> Json
withVersus path = filling path (encodeJson constants.beforeVersus)

-- | path の先にない項目だけを補う。同じ名前の項目があれば、保存してあるほうを使う。
-- | path の先が null なら(対戦をしていないときなど)、何もしない。
filling :: Array String -> Json -> Json -> Json
filling path values = foldr (\name change -> onObject (Object.update (Just <<< change) name)) add path
  where
  add = onObject (Object.union <@> caseJsonObject Object.empty identity values)
  onObject change json = caseJsonObject json (fromObject <<< change) json

-- | 開いたときに読む、保存してあるすべての値。
type Kept = { prefs :: Maybe Prefs, records :: Maybe Records, game :: Maybe Saved }

-- | すべて読む。読めなかったものは Nothing になり、残りには影響しない。
loadAll :: Effect Kept
loadAll = { prefs: _, records: _, game: _ } <$> load prefs <*> load records <*> load game

-- | 保存がないとき、読めないとき、形が古いときは Nothing。
load :: forall a. DecodeJson a => Slot a -> Effect (Maybe a)
load slot@(Slot { name }) = do
  source <- try (window >>= localStorage >>= Storage.getItem name)
  pure (either (const Nothing) (_ >>= decode slot) source)

-- | 保存してある文字列を値に直す。
decode :: forall a. DecodeJson a => Slot a -> String -> Maybe a
decode (Slot { upgrade }) text = hush (parseJson text >>= decodeJson <<< upgrade)

-- | 値を、保存する文字列に直す。
encode :: forall a. EncodeJson a => Slot a -> a -> String
encode _ = stringify <<< encodeJson

-- | 保存する。容量が足りないときなどの失敗は無視する。
save :: forall a. EncodeJson a => Slot a -> a -> Effect Unit
save slot@(Slot { name }) value =
  void (try (window >>= localStorage >>= Storage.setItem name (encode slot value)))

-- | 消す。保存と同じく、失敗は無視する。
remove :: forall a. Slot a -> Effect Unit
remove (Slot { name }) = void (try (window >>= localStorage >>= Storage.removeItem name))
