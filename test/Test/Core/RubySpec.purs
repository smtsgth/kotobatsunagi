module Test.Core.RubySpec (spec) where

import Prelude

import Core.Config (DictionaryInfo)
import Core.Ruby (Rubies, read, textRuby, units, wordRuby)
import Data.String (Pattern(..), Replacement(..), replaceAll)
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Test.Fixture (shipped)
import Test.Spec (Spec, before, describe, it)
import Test.Spec.Assertions (shouldEqual)
import Tools.Files (readPublic)

-- | 同梱の表。
bundled :: Aff Rubies
bundled = do
  { dictionary } <- shipped
  liftEffect (load dictionary)
  where
  load :: DictionaryInfo -> Effect Rubies
  load { joyoList, rubyList } = read <$> readPublic joyoList <*> readPublic rubyList

-- | 見やすいよう、よみの印を {漢字|よみ} に直す。
shown :: String -> String
shown = replaceAll (Pattern "\xfff9") (Replacement "{") >>> replaceAll (Pattern "\xfffa") (Replacement "|") >>> replaceAll (Pattern "\xfffb") (Replacement "}")

spec :: Spec Unit
spec = describe "Core.Ruby" $ before bundled do
  it "常用漢字表にある漢字と読みだけの語には、よみを付けない" \rubies -> do
    let same form word = wordRuby rubies form word `shouldEqual` form
    same "学校" "がっこう"
    -- 音の変わり方、送りがなの省き方、付表の語、くり返しの「々」
    same "反応" "はんのう"
    same "手紙" "てがみ"
    same "受付" "うけつけ"
    same "明日" "あす"
    same "人々" "ひとびと"
    same "ビー玉" "びいだま"

  it "表にない漢字と、表にない読み方をする語によみを付ける" \rubies -> do
    let marked form word = shown (wordRuby rubies form word)
    -- 表にない漢字が1字でも混じれば、語の全体に付ける
    marked "慰撫" "いぶ" `shouldEqual` "{慰撫|いぶ}"
    -- 送りがなには付けず、漢字の続く所ごとに分ける
    marked "掻き集め" "かきあつめ" `shouldEqual` "{掻|か}き{集|あつ}め"
    marked "躊躇う" "ためらう" `shouldEqual` "{躊躇|ためら}う"
    -- 表にある漢字でも、読み方が表になければ付ける
    marked "身体" "からだ" `shouldEqual` "{身体|からだ}"
    marked "身体" "しんたい" `shouldEqual` "身体"
    marked "小路" "こうじ" `shouldEqual` "{小路|こうじ}"

  it "文の中の語に付け、別の語の途中や、読みの書いてある所には付けない" \rubies -> do
    let marked = shown <<< textRuby rubies
    marked "味噌と醤油で炒めた料理" `shouldEqual` "{味噌|みそ}と{醤油|しょうゆ}で{炒|いた}めた料理"
    marked "銀行などの平等な扱い" `shouldEqual` "銀行などの平等な扱い"
    marked "杵（きね）でつく" `shouldEqual` "杵（きね）でつく"

  it "よみの付いた所は、1文字として数える" \rubies ->
    map shown (units (textRuby rubies "味噌汁の具")) `shouldEqual` [ "{味噌汁|みそしる}", "の", "具" ]

  it "表がなければ、よみを付けない" \_ -> do
    let empty = read "" ""
    textRuby empty "味噌" `shouldEqual` "味噌"
