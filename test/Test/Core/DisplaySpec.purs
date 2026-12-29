module Test.Core.DisplaySpec (spec) where

import Prelude

import App.Prefs as Prefs
import App.Storage (decode, encode)
import App.Storage as Storage
import Core.Config.Parse (ConfigError(..))
import Core.Display (Place(..), parseDisplay, usable)
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), Replacement(..), replace)
import Data.Tuple (Tuple(..))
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
      picked = defaults { hand { place = Bottom, rows = Just 2 }, meaning { seconds = Just 5 } }
      stale = picked { meaning { seconds = Just 7 } }
      kept = decode Storage.prefs (encode Storage.prefs Prefs.fresh { display = Just picked })
    map (Prefs.display display) kept `shouldEqual` Just picked
    usable display stale `shouldEqual` picked { meaning = defaults.meaning }

  it "選択肢にない初期値や、知らない位置を拒む" do
    { display: source } <- sources
    for_
      [ Tuple "\"place\": \"below\", \"rows\": null" "\"place\": \"below\", \"rows\": 9"
      , Tuple "\"place\": \"below\", \"rows\": null" "\"place\": \"header\", \"rows\": null"
      ]
      \(Tuple from to) -> field (replace (Pattern from) (Replacement to) source) "defaults.hand"
    field (replace (Pattern "\"place\": \"below\"") (Replacement "\"place\": \"left\"") source) "defaults.hand.place"
  where
  field source expected = case parseDisplay "display.json" source of
    Right _ -> fail "誤りを見つけられなかった"
    Left (ConfigError at _) -> at.field `shouldEqual` expected
