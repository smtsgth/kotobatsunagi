module Test.Core.DisplaySpec (spec) where

import Prelude

import App.Prefs as Prefs
import App.Storage (decode, encode)
import App.Storage as Storage
import Core.Config.Parse (ConfigError(..))
import Core.Display (Place(..), fromTenths, parseDisplay, tenths, usable)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), Replacement(..), replace)
import Test.Fixture (shipped, sources)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail, shouldEqual)

spec :: Spec Unit
spec = describe "Core.Display" do
  it "初期値は、表示を選べるようになる前の見た目と同じ" do
    { display } <- shipped
    Prefs.display display Prefs.fresh `shouldEqual`
      { counts: { place: Header, rows: Nothing, seconds: Nothing }
      , hand: { place: Below, rows: Nothing, seconds: Nothing }
      , score: { place: Above, rows: Just 1, seconds: Nothing }
      , meaning: { place: Auto, rows: Nothing, seconds: Nothing }
      }

  it "選んだものを保存して読め、選択肢からなくなった表示だけ初期値に戻る" do
    { display } <- shipped
    let
      { defaults } = display
      picked = defaults { hand { place = Bottom, rows = Just 2 }, meaning { seconds = Just 2.3 } }
      stale = picked { meaning { seconds = Just 30.1 } }
      saved = encode Storage.prefs Prefs.fresh { display = Just picked }
      load = map (Prefs.display display) <<< decode Storage.prefs
    load saved `shouldEqual` Just picked
    usable display stale `shouldEqual` picked { meaning = defaults.meaning }
    -- 時間を決まった秒数から選んでいたときの保存も、そのまま使う
    load (replace (Pattern "\"seconds\":2.3") (Replacement "\"seconds\":30") saved) `shouldEqual` Just picked { meaning { seconds = Just 30.0 } }

  it "表示時間を、0.1秒ずつ、ずれずに数える" do
    map (tenths <<< fromTenths) (Array.range 1 300) `shouldEqual` Array.range 1 300
    fromTenths 23 `shouldEqual` 2.3

  it "選択肢にない初期値や、知らない位置を拒む" do
    { display: source } <- sources
    let broken from to = field (replace (Pattern from) (Replacement to) source)
    broken "\"place\": \"below\", \"rows\": null" "\"place\": \"below\", \"rows\": 9" "defaults.hand"
    broken "\"place\": \"below\"" "\"place\": \"left\"" "defaults.hand.place"
    broken "\"least\": 0.1, \"most\": 20" "\"least\": 0, \"most\": 20" "choices.score.seconds.least"
    broken "\"most\": 20, \"usual\": 3" "\"most\": 20, \"usual\": 21" "choices.score.seconds.usual"
    -- 得点の下は、語数と補充だけで選べる
    broken "\"place\": \"below\"" "\"place\": \"header\"" "defaults.hand.place"
  where
  field source expected = case parseDisplay "display.json" source of
    Right _ -> fail "誤りを見つけられなかった"
    Left (ConfigError at _) -> at.field `shouldEqual` expected
