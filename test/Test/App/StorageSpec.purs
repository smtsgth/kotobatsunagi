-- | これまでに保存したものを読めることを確かめる。
-- | test/saved/ には、公開した版が実際に保存した文字列をそのまま置く。読めなくなる変更を見つけるための
-- | ものなので、テストが失敗しても、ファイルのほうを直してはいけない。
module Test.App.StorageSpec (spec) where

import Prelude

import App.Storage (Slot, decode, encode)
import App.Storage as Storage
import Core.Bundled (constants)
import Core.Records as Records
import Data.Argonaut.Decode (class DecodeJson)
import Data.Argonaut.Encode (class EncodeJson)
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), Replacement(..), replace, trim)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Node.Encoding (Encoding(..))
import Node.FS.Sync (readTextFile)
import Test.Fixture (shipped)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail, shouldEqual)

spec :: Spec Unit
spec = describe "App.Storage" do
  it "保存する場所の名前は、最初の版から変わらない" $
    constants.storage `shouldEqual`
      { prefs: "letterclear.prefs", records: "letterclear.records", game: "letterclear.game" }

  it "これまでの設定を読め、書き直しても同じ形になる" $
    kept Storage.prefs "prefs" \prefs -> do
      prefs.background `shouldEqual` Just "shippo"
      prefs.music `shouldEqual` Just "asagiri"

  it "途中のプレイを読め、書き直しても同じ形になる" $
    kept Storage.game "game" \{ state } ->
      state.supply.nextId `shouldEqual` 30

  it "これまでの記録を読め、同じルールの記録として見つかる" do
    { rules } <- shipped
    kept Storage.records "records" \records ->
      Records.best rules rules.defaults records `shouldEqual` Just 40

kept :: forall a. DecodeJson a => EncodeJson a => Slot a -> String -> (a -> Aff Unit) -> Aff Unit
kept slot name check = do
  source <- trim <$> liftEffect (readTextFile UTF8 ("test/saved/" <> name <> ".json"))
  case decode slot source of
    Nothing -> fail "読めない"
    Just value -> do
      foldl (\text item -> replace (Pattern item) (Replacement "") text) (encode slot value) later
        `shouldEqual` source
      check value
  where
  -- 保存した版より後に足した、なくてもよい項目。読み戻すと null になる
  later = [ ",\"match\":null", "\"versus\":null," ]
