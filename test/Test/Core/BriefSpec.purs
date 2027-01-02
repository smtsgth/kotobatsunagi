-- | 単語の意味を簡素な説明に直すテスト。
module Test.Core.BriefSpec (spec) where

import Prelude

import Core.Brief (brief)
import Core.Config (letters)
import Core.Dictionary as Dictionary
import Core.Meanings (lookup, parse)
import Core.Ruby as Ruby
import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), maybe)
import Data.String (Pattern(..), split)
import Data.Tuple (Tuple(..))
import Effect.Class (liftEffect)
import Test.Fixture (shipped)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)
import Tools.Files (readPublic)

spec :: Spec Unit
spec = describe "Core.Brief" do
  it "始めの1文だけにし、原語、補足、結びを省く" $ same
    [ Tuple "イタリア料理のソース。肉にかける。イタリア語の sugo から" "イタリア料理のソース"
    , Tuple "英語の one から。数の1" "数の1"
    , Tuple "明るい、という意味。英語の bright から" "明るい"
    , Tuple "水中（川など）にすむ生き物のことである。" "水中にすむ生き物"
    , Tuple "物を書くこと、またはその文字を指す。" "物を書くこと"
    , Tuple "別名とも呼ばれ、山に咲く花である。" "山に咲く花"
    , Tuple "食べること" "食べること"
    ]

  it "省くと意味が変わる所は残す" $ same
    [ Tuple "鳥（ニワトリを除く）の卵。" "鳥（ニワトリを除く）の卵"
    , Tuple "少し（も）。" "少し（も）"
    , Tuple "（水中を泳ぐ）魚の群れ。" "水中を泳ぐ魚の群れ"
    , Tuple "だれでも入れる。ただし、夜は閉まる。" "だれでも入れる。ただし、夜は閉まる"
    , Tuple "「歩く。走る。」という合図。" "「歩く。走る。」という合図"
    ]

  it "略す前の形だけで分かりにくい語には、次の文も添える" $ same
    [ Tuple "「シネマ」の略。映画。フランス語の ciné から" "「シネマ」の略。映画" ]

  it "何の仲間かしか分からない文には、中身を説明する文も添える" $ same
    [ Tuple "職業病の一つ。粉を吸い込んで起こる肺の病気である。" "職業病の一つ。粉を吸い込んで起こる肺の病気"
    , Tuple "蛸の一種。学名:Octopus。別名、いいだこ。砂地にすむ。" "蛸の一種。砂地にすむ"
    , Tuple "木管楽器の一種で、長さの違う管を束ねたものである。" "木管楽器の一種で、長さの違う管を束ねたもの"
    , Tuple "上がゆったりとした、はかまの一種。昔のもの。" "上がゆったりとした、はかまの一種"
    ]

  it "読みをくり返すだけの文は使わない" do
    brief "ぶた" "ぶた。イノシシ科の動物。" `shouldEqual` "イノシシ科の動物"
    brief "とん" "ぶた。イノシシ科の動物。" `shouldEqual` "ぶた"
    brief "きやつと" "キャット。猫。" `shouldEqual` "猫"

  it "同梱のどの意味も、文字を足したり並べ替えたりせずに短くし、空にしない" do
    { dictionary } <- shipped
    source <- liftEffect (readPublic dictionary.meaningList)
    let
      meanings = parse dictionary.meaningSources (Ruby.read "" "") "" source
      words = Array.mapMaybe (Array.head <<< split (Pattern " ")) (Dictionary.lines source)
      wrong word meaning = let short = brief word meaning in short == "" || not (within meaning short)
    Array.filter (\word -> Array.any (maybe false (wrong word) <<< _.meaning) (lookup meanings word)) words `shouldEqual` []
  where
  same pairs = for_ pairs \(Tuple meaning short) -> brief "よみ" meaning `shouldEqual` short

  -- short が、meaning から文字を抜いただけのものか
  within meaning short = Array.null (Array.foldl next (letters short) (letters meaning))
  next rest letter = case Array.uncons rest of
    Just { head, tail } | head == letter -> tail
    _ -> rest
