-- | 端末のブラウザ内(localStorage)への保存。保存できない環境でも、遊べなくなることはない。
-- |
-- | 保存する名前と、値の JSON の形を変えると、それまでの保存は読めなくなる。
module App.Storage
  ( Saved
  , Slot
  , decode
  , encode
  , game
  , load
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
import Data.Argonaut.Core (stringify)
import Data.Argonaut.Decode (class DecodeJson, decodeJson, parseJson)
import Data.Argonaut.Encode (class EncodeJson, encodeJson)
import Data.Either (either, hush)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Exception (try)
import Web.HTML (window)
import Web.HTML.Window (localStorage)
import Web.Storage.Storage as Storage

-- | 保存する場所の名前と、そこに入る値の型。
newtype Slot :: Type -> Type
newtype Slot a = Slot String

-- | 途中のプレイ。始めたときのルールの設定も一緒に残す。match は対戦の様子で、1人のプレイでは Nothing。
type Saved = { settings :: Settings, state :: State, match :: Maybe Match }

-- 名前は src/constants.json にある。題名を付ける前からのもので、保存を引き継ぐために変えない

prefs :: Slot Prefs
prefs = Slot constants.storage.prefs

records :: Slot Records
records = Slot constants.storage.records

game :: Slot Saved
game = Slot constants.storage.game

-- | 保存がないとき、読めないとき、形が古いときは Nothing。
load :: forall a. DecodeJson a => Slot a -> Effect (Maybe a)
load slot@(Slot name) = do
  source <- try (window >>= localStorage >>= Storage.getItem name)
  pure (either (const Nothing) (_ >>= decode slot) source)

-- | 保存してある文字列を値に直す。
decode :: forall a. DecodeJson a => Slot a -> String -> Maybe a
decode _ text = hush (parseJson text >>= decodeJson)

-- | 値を、保存する文字列に直す。
encode :: forall a. EncodeJson a => Slot a -> a -> String
encode _ = stringify <<< encodeJson

-- | 保存する。容量が足りないときなどの失敗は無視する。
save :: forall a. EncodeJson a => Slot a -> a -> Effect Unit
save slot@(Slot name) value =
  void (try (window >>= localStorage >>= Storage.setItem name (encode slot value)))

remove :: forall a. Slot a -> Effect Unit
remove (Slot name) = void (try (window >>= localStorage >>= Storage.removeItem name))
