-- | 長い意味を画面に分けるテスト。
module Test.UI.PagesSpec (spec) where

import Prelude

import Core.Config (letters)
import Data.Array as Array
import Data.Foldable (sum)
import Data.String (joinWith)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)
import UI.Pages (pack, paginate)

spec :: Spec Unit
spec = describe "UI.Pages" do
  it "収まるものは分けず、収まらなければ行の間で分ける" do
    split [ "猫: 動物", "根粉: 根の粉" ] >>= shouldEqual [ [ "猫: 動物", "根粉: 根の粉" ] ]
    split [ "一", "二", "三", "四" ] >>= shouldEqual [ [ "一", "二", "三" ], [ "四" ] ]
    split [] >>= shouldEqual []

  it "1つで収まらない行は、文の終わり、読点、語の間の順に切り、続きの後に次の行を詰める" do
    split [ "あいうえおかきくけこさしすせそたちつ。なにぬねのはひふへほまみむ", "次" ] >>= shouldEqual
      [ [ "あいうえおかきくけこさしすせそたちつ。" ], [ "なにぬねのはひふへほまみむ", "次" ] ]
    split [ "あいうえおかきくけこさしすせそたちつ、なにぬねのはひふへほまみむ" ] >>= shouldEqual
      [ [ "あいうえおかきくけこさしすせそたちつ、" ], [ "なにぬねのはひふへほまみむ" ] ]
    split [ "あいうえおかきくけこさしすせそたちつてとなにぬねのはhello" ] >>= shouldEqual
      [ [ "あいうえおかきくけこさしすせそたちつてとなにぬねのは" ], [ "hello" ] ]

  it "切りのよい所がなくても、すべての文字を順に出す" do
    let long = joinWith "" (Array.replicate 100 "漢")
    pages <- split [ long ]
    joinWith "" (join pages) `shouldEqual` long
    map (map (Array.length <<< letters)) pages `shouldEqual` [ [ 30 ], [ 30 ], [ 30 ], [ 10 ] ]

  it "途中で切らない並びでは、収まらない行だけを1画面にする" do
    let packed = pack \lines -> pure (sum lines <= 3)
    packed [ 1, 1, 1, 2, 5, 1, 2 ] >>= shouldEqual [ [ 1, 1, 1 ], [ 2 ], [ 5 ], [ 1, 2 ] ]
    packed [] >>= shouldEqual []

  it "1文字も入らない欄では、分けずに出す" do
    paginate (const (pure false)) [ "猫: 動物", "根粉" ] >>= shouldEqual [ [ "猫: 動物" ], [ "根粉" ] ]
  where
  -- 1行に10文字、3行まで入る欄
  split = paginate \lines -> pure (sum (map rows lines) <= 3)
  rows line = (Array.length (letters line) + 9) / 10
