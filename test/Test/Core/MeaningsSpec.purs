module Test.Core.MeaningsSpec (spec) where

import Prelude

import Core.Dictionary as Dictionary
import Core.Meanings (Glossary(..), lookup, parse, shortened)
import Core.Ruby as Ruby
import Data.Array as Array
import Data.Maybe (Maybe(..), isJust, isNothing)
import Data.String (Pattern(..), contains, joinWith, split)
import Effect.Class (liftEffect)
import Test.Fixture (shipped)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)
import Tools.Files (readDictionary, readPublic)

-- よみを付けない表
plain :: Ruby.Rubies
plain = Ruby.read "" ""

spec :: Spec Unit
spec = describe "Core.Meanings" do
  it "同じ読みの語を、書かれた順に返す" do
    let meanings = parse [] plain "" "はし 橋:川に掛けるもの/箸:食べ物を挟む棒\nはしら 柱:支える木\nのみち 野道/野路\n"
    lookup meanings "はし" `shouldEqual`
      [ { form: "橋", meaning: Just "川に掛けるもの", source: Nothing }, { form: "箸", meaning: Just "食べ物を挟む棒", source: Nothing } ]
    lookup meanings "はしら" `shouldEqual` [ { form: "柱", meaning: Just "支える木", source: Nothing } ]

  it "意味のない語は書き方だけを、一覧にない語は空を返す" do
    let meanings = parse [] plain "" "のみち 野道/野路\nはしら 柱:支える木\n"
    lookup meanings "のみち" `shouldEqual` [ { form: "野道", meaning: Nothing, source: Nothing }, { form: "野路", meaning: Nothing, source: Nothing } ]
    lookup meanings "はし" `shouldEqual` []
    lookup meanings "んん" `shouldEqual` []

  it "引用した意味には、出典の名前が付く" do
    let
      source = { mark: "k", name: "辞典", url: "", license: "", licenseUrl: "" }
      meanings = parse [ source ] plain "" "はし 橋:川に掛けるもの@k/箸:食べ物を挟む棒\n"
    lookup meanings "はし" `shouldEqual`
      [ { form: "橋", meaning: Just "川に掛けるもの", source: Just "辞典" }, { form: "箸", meaning: Just "食べ物を挟む棒", source: Nothing } ]

  it "簡素な説明に切り替えられ、出典はそのまま付き、元にも戻せる" do
    let
      source = { mark: "k", name: "辞典", url: "", license: "", licenseUrl: "" }
      glossary = Ready (parse [ source ] plain "" "はし 橋:川に掛けるもの。また、その工事。@k/箸\n")
      found = case _ of
        Ready meanings -> lookup meanings "はし"
        _ -> []
      bridge words = [ { form: "橋", meaning: Just words, source: Just "辞典" }, { form: "箸", meaning: Nothing, source: Nothing } ]
    found (shortened true glossary) `shouldEqual` bridge "川に掛けるもの"
    found (shortened false (shortened true glossary)) `shouldEqual` bridge "川に掛けるもの。また、その工事。"

  it "簡素な説明では、短く書き直したものがあれば、それを使う" do
    let
      meanings = parse [] plain "はし 橋:川を渡る道\n" "はし 橋:川に掛けるもの。また、その工事。/箸:食べ物を挟む棒。2本で使う。\n"
      found short = case shortened short (Ready meanings) of
        Ready ready -> map _.meaning (lookup ready "はし")
        _ -> []
    found true `shouldEqual` [ Just "川を渡る道", Just "食べ物を挟む棒" ]
    found false `shouldEqual` [ Just "川に掛けるもの。また、その工事。", Just "食べ物を挟む棒。2本で使う。" ]

  it "同梱の短い説明は、読みの順に並び、どれも意味のある語のもので、記号を含まない" do
    config <- shipped
    source <- liftEffect (readPublic config.dictionary.meaningList)
    briefs <- liftEffect (readPublic config.dictionary.briefList)
    let
      meanings = parse [] plain "" source
      rows = map (split (Pattern " ")) (Dictionary.lines briefs)
      readings = Array.mapMaybe Array.head rows
      -- 1行は「読み 書き方:説明/書き方:説明」。始めの空白から後は、「touch method」のように空白を含むことがある。
      -- 説明に区切りの記号があると、数が合わなくなる
      broken row = case Array.uncons row of
        Just { head: word, tail } ->
          let
            known = Array.mapMaybe (\{ form, meaning } -> form <$ meaning) (lookup meanings word)
          in
            flip Array.any (split (Pattern "/") (joinWith " " tail)) \item -> case split (Pattern ":") item of
              [ form, said ] -> said == "" || contains (Pattern "@") said || not (Array.elem form known)
              _ -> true
        Nothing -> true
    Array.null rows `shouldEqual` false
    Array.nub (Array.sort readings) `shouldEqual` readings
    Array.filter broken rows `shouldEqual` []

  it "同梱の意味の一覧は、単語の一覧と同じ並びで、どの行も引け、やさしい語にはすべて意味がある" do
    config <- shipped
    source <- liftEffect (readPublic config.dictionary.meaningList)
    easy <- liftEffect (readPublic config.dictionary.easyWordList)
    dictionary <- liftEffect (readDictionary config)
    let
      meanings = parse config.dictionary.meaningSources plain "" source
      listed = Array.mapMaybe (Array.head <<< split (Pattern " ")) (Dictionary.lines source)
      explained word = Array.any (isJust <<< _.meaning) (lookup meanings word)
      -- 「@」の後の印が、どれも dictionary.json の出典にあること
      marks = Array.nub (Array.mapMaybe (\part -> Array.last =<< Array.tail (split (Pattern "@") part)) (Dictionary.lines source >>= split (Pattern "/")))
      blank { form, meaning } = form == "" || meaning == Just ""
    Array.sort marks `shouldEqual` Array.sort (map _.mark config.dictionary.meaningSources)
    Array.filter (not <<< Dictionary.contains dictionary) listed `shouldEqual` []
    Array.filter (\word -> let found = lookup meanings word in Array.null found || Array.any blank found) listed `shouldEqual` []
    -- 意味と書き方だけの語は、同じ行に並ばない。並ぶのは、意味の文の「/」で語が切れたとき
    Array.filter (\word -> explained word && Array.any (isNothing <<< _.meaning) (lookup meanings word)) listed `shouldEqual` []
    Array.filter (not <<< explained) (Dictionary.lines easy) `shouldEqual` []
    isNothing (Array.head listed) `shouldEqual` false
    -- カタカナ語は、代表の書き方の「スポイル」ではなく、読みに合う書き方で載っている
    map _.form (lookup meanings "すぽいるず") `shouldEqual` [ "スポイルズ" ]
    -- 小さい文字と大きい文字だけが違う読みでは、書き方も意味も別になる
    map _.form (lookup meanings "びょういん") `shouldEqual` [ "病院" ]
    map _.form (lookup meanings "びよういん") `shouldEqual` [ "美容院" ]
