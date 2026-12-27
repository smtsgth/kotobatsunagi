module Test.App.PrefsSpec (spec) where

import Prelude

import App.Prefs (chosen, effectStep, effectVolume, fresh, musicOff, musicStep, musicVolume, playlist)
import Data.Array as Array
import Data.Maybe (Maybe(..))
import Test.Fixture (shipped)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)

spec :: Spec Unit
spec = describe "App.Prefs" do
  it "選んでいないときや、選んだものがなくなったときは、先頭にする" do
    let options = [ { id: "a" }, { id: "b" } ]
    chosen (Just "b") options `shouldEqual` Just { id: "b" }
    chosen (Just "c") options `shouldEqual` Just { id: "a" }
    chosen Nothing options `shouldEqual` Just { id: "a" }

  it "音量は、選んでいなければ初期値、段の数を超えていればいちばん上にする" do
    { sound } <- shipped
    musicStep sound fresh `shouldEqual` sound.musicStep
    effectStep sound fresh `shouldEqual` sound.effectStep
    musicStep sound fresh { musicStep = Just 99 } `shouldEqual` sound.volumeSteps
    musicVolume sound fresh { musicStep = Just 99 } `shouldEqual` sound.musicVolume
    effectVolume sound fresh { soundStep = Just 0 } `shouldEqual` 0.0

  it "効果音を切ると、段にかかわらず鳴らさない" do
    { sound } <- shipped
    effectVolume sound fresh { sound = false, soundStep = Just 5 } `shouldEqual` 0.0

  it "曲は、選んだ1曲、すべて、なしのどれかになる" do
    { sound } <- shipped
    let ids = map _.id (playlist sound fresh)
    ids `shouldEqual` map _.id sound.tunes
    map _.id (playlist sound fresh { music = Array.last ids }) `shouldEqual` Array.takeEnd 1 ids
    map _.id (playlist sound fresh { music = Just musicOff }) `shouldEqual` []
