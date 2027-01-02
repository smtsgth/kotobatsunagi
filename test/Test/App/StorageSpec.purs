-- | これまでに保存したものを読めることを確かめる。
-- | test/saved/ には、公開した版が実際に保存した文字列をそのまま置く。読めなくなる変更を見つけるための
-- | ものなので、テストが失敗しても、ファイルのほうを直してはいけない。
module Test.App.StorageSpec (spec) where

import Prelude

import App.Storage (Slot, decode, encode)
import App.Storage as Storage
import Core.Bundled (constants)
import Core.Config (Directions(..), Hand(..))
import Core.Records as Records
import Data.Argonaut.Decode (class DecodeJson)
import Data.Argonaut.Encode (class EncodeJson)
import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.String (Pattern(..), Replacement(..), contains, replace, trim)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Node.Encoding (Encoding(..))
import Node.FS.Sync (readTextFile)
import Test.Fixture (shipped)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail, shouldEqual, shouldSatisfy)

spec :: Spec Unit
spec = describe "App.Storage" do
  it "保存する場所の名前は、最初の版から変わらない" $
    constants.storage `shouldEqual`
      { prefs: "letterclear.prefs", records: "letterclear.records", game: "letterclear.game" }

  it "これまでの設定を読め、書き直しても同じ値になる" $
    kept Storage.prefs "prefs" \prefs -> do
      -- 「置く」だけの設定は、選べるようになる前の値になる
      map _.place prefs.settings `shouldEqual` Just { minWordLength: 3, hand: Drawn 5, filled: 50 }
      map _.keep prefs.settings `shouldEqual` Just false
      -- 次に始めるプレイからは、新しい向きも読む
      map _.directions prefs.settings `shouldEqual` Just AllWays
      -- 小さい「っゃゅょ」の駒も使う
      map _.small prefs.settings `shouldEqual` Just true
      prefs.background `shouldEqual` Just "shippo"
      prefs.music `shouldEqual` Just "asagiri"

  it "途中のプレイを読め、書き直しても同じ値になる" $
    kept Storage.game "game" \{ settings, state } -> do
      settings.place `shouldEqual` { minWordLength: 3, hand: Drawn 5, filled: 50 }
      -- 途中のプレイは、始めたときの決まりのまま
      settings.directions `shouldEqual` Straight
      settings.small `shouldEqual` false
      state.supply.nextId `shouldEqual` 30
      -- 単語になった駒を覚える前の保存
      state.joined `shouldEqual` Set.empty

  it "「置く」だけの設定に後から足した項目がない保存も、選んであった値を残して読める" do
    source <- liftEffect (readTextFile UTF8 "test/saved/prefs.json")
    let
      before = "\"control\":\"place\","
      chosen = before <> "\"place\":{\"minWordLength\":2,\"hand\":20},"
    source `shouldSatisfy` contains (Pattern before)
    (map _.place <<< _.settings =<< decode Storage.prefs (replace (Pattern before) (Replacement chosen) source))
      `shouldEqual` Just { minWordLength: 2, hand: Drawn 20, filled: 50 }

  it "パスを選べるようになる前の対戦を読め、パスありになる" do
    kept Storage.prefs "versus-prefs" \prefs -> do
      map _.passing prefs.versus `shouldEqual` Just true
      (prefs.versus >>= _.turnSeconds) `shouldEqual` Just 30
    kept Storage.game "versus-game" \{ match } -> do
      map _.versus.passing match `shouldEqual` Just true
      (_.score <$> (match >>= _.players >>> Array.head)) `shouldEqual` Just 40

  it "これまでの記録を読め、同じルールの記録として見つかる" do
    { rules } <- shipped
    kept Storage.records "records" \records ->
      Records.best rules (rules.defaults { small = false }) records `shouldEqual` Just 40

-- | test/saved/ の、公開した版が実際に保存した文字列を読み、値を check で確かめる。
kept :: forall a. DecodeJson a => EncodeJson a => Slot a -> String -> (a -> Aff Unit) -> Aff Unit
kept slot name check = do
  source <- trim <$> liftEffect (readTextFile UTF8 ("test/saved/" <> name <> ".json"))
  case decode slot source of
    Nothing -> fail "読めない"
    Just value -> do
      -- 後から足した項目が増えるだけで、書き直したものからも同じ値を読める
      map (encode slot) (decode slot (encode slot value)) `shouldEqual` Just (encode slot value)
      check value
