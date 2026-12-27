module Test.Core.MeaningsSpec (spec) where

import Prelude

import Core.Dictionary as Dictionary
import Core.Meanings (lookup, parse)
import Data.Array as Array
import Data.Maybe (Maybe(..), isJust, isNothing)
import Data.String (Pattern(..), split)
import Effect.Class (liftEffect)
import Test.Fixture (shipped)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)
import Tools.Files (readDictionary, readPublic)

spec :: Spec Unit
spec = describe "Core.Meanings" do
  it "同じ読みの語を、書かれた順に返す" do
    let meanings = parse "はし 橋:川に掛けるもの/箸:食べ物を挟む棒\nはしら 柱:支える木\nのみち 野道/野路\n"
    lookup meanings "はし" `shouldEqual`
      [ { form: "橋", meaning: Just "川に掛けるもの" }, { form: "箸", meaning: Just "食べ物を挟む棒" } ]
    lookup meanings "はしら" `shouldEqual` [ { form: "柱", meaning: Just "支える木" } ]

  it "意味のない語は書き方だけを、一覧にない語は空を返す" do
    let meanings = parse "のみち 野道/野路\nはしら 柱:支える木\n"
    lookup meanings "のみち" `shouldEqual` [ { form: "野道", meaning: Nothing }, { form: "野路", meaning: Nothing } ]
    lookup meanings "はし" `shouldEqual` []
    lookup meanings "んん" `shouldEqual` []

  it "同梱の意味の一覧は、単語の一覧と同じ並びで、どの行も引け、やさしい語にはすべて意味がある" do
    config <- shipped
    source <- liftEffect (readPublic config.dictionary.meaningList)
    easy <- liftEffect (readPublic config.dictionary.easyWordList)
    dictionary <- liftEffect (readDictionary config)
    let
      meanings = parse source
      listed = Array.mapMaybe (Array.head <<< split (Pattern " ")) (Dictionary.lines source)
      explained word = Array.any (isJust <<< _.meaning) (lookup meanings word)
      blank { form, meaning } = form == "" || meaning == Just ""
    Array.filter (not <<< Dictionary.contains dictionary) listed `shouldEqual` []
    Array.filter (\word -> let found = lookup meanings word in Array.null found || Array.any blank found) listed `shouldEqual` []
    Array.filter (not <<< explained) (Dictionary.lines easy) `shouldEqual` []
    isNothing (Array.head listed) `shouldEqual` false
