module Test.Core.RecordsSpec (spec) where

import Prelude

import Core.Config (Amount(..), Control(..), Directions(..), Hand(..))
import Core.Game (start)
import Core.Records (Entry, best, entryOf, for, insert)
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), Replacement(..), replace)
import Data.Tuple (Tuple(..))
import Foreign.Object as Object
import Test.Fixture (setupWith, shipped)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)

-- | 得点と日付だけを決めた記録。
entry :: Int -> String -> Entry
entry score date = { score, date, words: 1, longest: "ねこ" }

spec :: Spec Unit
spec = describe "Core.Records" do
  it "得点の高い順に、決まった数だけ残す。同じ得点なら先の記録が上" do
    { rules } <- shipped
    let
      scores = [ entry 40 "a", entry 90 "b", entry 90 "c", entry 10 "d", entry 250 "e", entry 160 "f" ]
      records = foldl (flip (insert rules rules.defaults)) Object.empty scores
    map _.date (for rules rules.defaults records) `shouldEqual` [ "e", "f", "b", "c", "a" ]
    best rules rules.defaults records `shouldEqual` Just 250

  it "設定の組み合わせが違えば、別の記録になる" do
    { rules } <- shipped
    let records = insert rules rules.defaults (entry 40 "a") Object.empty
    best rules (rules.defaults { refill = Limited 70 }) records `shouldEqual` Nothing

  it "形を選べるようにする前の長方形の記録を読める。形が違えば分ける" do
    { rules } <- shipped
    let
      old = """{"timeLimitSeconds":null,"refill":30,"minWordLength":2,"hints":3,"control":"trace","board":{"rows":6,"columns":5}}"""
    -- 小さい「っゃゅょ」の駒がなかった頃の記録は、「なし」の記録になる
    for rules (rules.defaults { small = false }) (Object.singleton old [ entry 40 "a" ]) `shouldEqual` [ entry 40 "a" ]
    best rules (rules.defaults { shape = Just "convex" }) (insert rules rules.defaults (entry 40 "a") Object.empty) `shouldEqual` Nothing

  it "好きな文字を置く記録は、配られた駒を置いていた頃の記録と混ぜない" do
    { rules } <- shipped
    let
      old = """{"timeLimitSeconds":null,"shape":null,"refill":0,"minWordLength":3,"hints":3,"control":"place","board":{"rows":6,"columns":5}}"""
      free = rules.defaults { control = Place, refill = Limited 0 }
      dealt = Object.fromFoldable (map (\name -> Tuple name [ entry 40 "a" ]) [ old, replace (Pattern "\"shape\":null,") (Replacement "") old ])
    for rules free dealt `shouldEqual` []
    for rules free (insert rules free (entry 90 "b") dealt) `shouldEqual` [ entry 90 "b" ]

  it "手持ちを選べるようにする前の「置く」の記録を読める。手持ちや最短の長さが違えば分ける" do
    { rules } <- shipped
    let
      old = """{"timeLimitSeconds":null,"refill":30,"minWordLength":3,"hints":3,"control":"place","board":{"rows":6,"columns":5}}"""
      records = Object.singleton old [ entry 40 "a" ]
      place = rules.defaults { control = Place, directions = Straight, small = false }
    best rules place records `shouldEqual` Just 40
    best rules (place { place { hand = Drawn 64 } }) records `shouldEqual` Nothing
    best rules (place { place { hand = OneEach } }) records `shouldEqual` Nothing
    best rules (place { keep = true }) records `shouldEqual` Nothing
    best rules (place { directions = AllWays }) records `shouldEqual` Nothing
    best rules (place { place { minWordLength = 2 } }) records `shouldEqual` Nothing
    -- 「置く」だけの設定は、ほかの操作の記録を分けない
    best rules (rules.defaults { place { hand = OneEach } }) (insert rules rules.defaults (entry 90 "b") Object.empty) `shouldEqual` Just 90

  it "始めに置いてある駒の割合が違えば、「置く」の記録を分ける。ほかの操作では分けない" do
    { rules } <- shipped
    let
      place percent = rules.defaults { control = Place, place { filled = percent } }
      records = insert rules (place 50) (entry 40 "a") Object.empty
    best rules (place 50) records `shouldEqual` Just 40
    best rules (place 20) records `shouldEqual` Nothing
    best rules (rules.defaults { place { filled = 20 } }) (insert rules rules.defaults (entry 90 "b") Object.empty) `shouldEqual` Just 90

  it "小さい「っゃゅょ」の有り無しで、記録を分ける" do
    { rules } <- shipped
    let records = insert rules rules.defaults (entry 90 "b") Object.empty
    best rules rules.defaults records `shouldEqual` Just 90
    best rules (rules.defaults { small = false }) records `shouldEqual` Nothing

  it "単語の向きは、なぞる操作の記録を分けない" do
    { rules } <- shipped
    best rules (rules.defaults { directions = Straight }) (insert rules rules.defaults (entry 90 "b") Object.empty) `shouldEqual` Just 90

  it "最短の長さが固定の操作では、選んであった長さの違いで分けない" do
    { rules } <- shipped
    let
      swap = rules.defaults { control = Swap }
      records = insert rules (swap { minWordLength = 2 }) (entry 90 "a") Object.empty
    best rules (swap { minWordLength = 3 }) records `shouldEqual` Just 90

  it "作った単語の数と、最も長い単語を残す" do
    config <- shipped
    setup <- setupWith config.tiles config [ "ねこ" ]
    let
      made word = { word, points: 0 }
      state = (start setup 1).state { score = 170, made = map made [ "ねこ", "さくら", "いるか" ] }
    entryOf "2026/1/2" state `shouldEqual` { score: 170, date: "2026/1/2", words: 3, longest: "さくら" }
