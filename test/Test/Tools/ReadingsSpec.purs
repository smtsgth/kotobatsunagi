-- | 辞書の CSV から読みを取り出す決まり(tools/readings.mjs)のテスト。
module Test.Tools.ReadingsSpec (spec) where

import Prelude

import Data.String (joinWith)
import Effect.Class (liftEffect)
import Test.Fixture (shipped)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)
import Tools.Readings (nounReadings, readSource)

spec :: Spec Unit
spec = describe "Tools.Readings" do
  it "小さい「っゃゅょ」を残し、ほかの小さい文字を大きい文字に直す" do
    [ noun "客" "キャク" "客", noun "規約" "キヤク" "規約", noun "カフェ" "カフェ" "カフェ" ] `gives` [ "きゃく", "きやく", "かふえ" ]

  it "普通名詞でない行を除く" do
    [ row "動詞" "切っ" "キッ" "切る", noun "切手" "キッテ" "切手" ] `gives` [ "きって" ]

  it "小さい文字を大きく書く古い書き方は、代表の書き方に合わせる" do
    [ noun "キヤツプ" "キヤツプ" "キャップ" ] `gives` [ "きゃっぷ" ]
    -- 「ー」のほかも長さが違う書き方には、合わせない
    [ noun "キツス" "キツス" "キス" ] `gives` [ "きつす" ]

  it "同じ語に大小だけが違う読みがあれば、小さいほうだけにする。別の語の読みは残す" do
    [ noun "けつこん" "ケツコン" "結婚", noun "結婚" "ケッコン" "結婚" ] `gives` [ "けっこん" ]
    [ noun "美容院" "ビヨウイン" "美容院", noun "病院" "ビョウイン" "病院" ] `gives` [ "びよういん", "びょういん" ]

  it "語の途中の形を除き、もともと「っ」で終わる語は残す" do
    [ noun "数学" "スウガッ" "数学", noun "っ切り" "ッキリ" "切り", noun "アッ" "アッ" "アッ" ] `gives` [ "あっ" ]

  it "dict/source.json に読みを書いた見出しは、その読みにする" do
    [ noun "ウォツカ" "ウォツカ" "ウォッカ", noun "ウォッカ" "ウォッカ" "ウォッカ" ] `gives` [ "うおつか", "うおっか" ]
  where
  gives rows expected = do
    { tiles } <- shipped
    source <- liftEffect readSource
    nounReadings source tiles [ joinWith "\n" rows ] `shouldEqual` expected

  noun = row "名詞"
  row category form reading normal =
    joinWith "," [ form, "0", "0", "0", form, category, "普通名詞", "一般", "*", "*", "*", reading, normal ]
