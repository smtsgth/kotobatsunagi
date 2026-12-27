-- | 経路の検査、作れる単語の探索、一直線の並びのテスト。
module Test.Core.WordsSpec (spec) where

import Prelude

import Core.Board (empty, refill)
import Core.Config (Amount(..))
import Core.Dictionary (contains, parse)
import Core.Random (fromSeed)
import Core.Words (Path, PathProblem(..), everywhere, longest, makeable, paths, through, validate)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.String (joinWith)
import Effect.Class (liftEffect)
import Foreign.Object as Object
import Test.Fixture (boardOf, failLeft)
import Test.QuickCheck (quickCheck', (<?>))
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)

spec :: Spec Unit
spec = do
  validating
  searching
  lining

validating :: Spec Unit
validating = describe "Core.Words の経路の検査" do
  it "縦、横、斜めの経路を通す" do
    check [ at 0 0, at 0 1, at 1 1, at 2 0 ] `shouldEqual` Right [ "ぬ", "い", "ね", "ま" ]
  it "離れた駒を拒む" do
    check [ at 0 0, at 2 0 ] `shouldEqual` Left NotAdjacent
  it "同じ駒の再使用を拒む" do
    check [ at 0 0, at 0 1, at 0 0 ] `shouldEqual` Left SameTileTwice
  it "盤の外と空きマスを拒む" do
    check [ at 0 0, at (-1) 0 ] `shouldEqual` Left NoTile
    check [ at 1 1, at 1 2 ] `shouldEqual` Left NoTile
  it "短すぎる経路と長すぎる経路を拒む" do
    check [ at 0 0 ] `shouldEqual` Left TooShort
    check [] `shouldEqual` Left TooShort
    check [ at 0 0, at 0 1, at 1 1, at 2 1, at 2 0 ] `shouldEqual` Left TooLong
  where
  at column row = { column, row }
  check path = map (map _.letter) (validate { min: 2, max: 4 } (boardOf [ "さ.ら", "いねこ", "ぬやま" ]) path)

searching :: Spec Unit
searching = describe "Core.Words の探索" do
  it "小さな盤面で、打ち切りなしの総当たりと一致する" do
    dictionary <- failLeft (parse tiles "ああい\nあい\nあいう\nいう\nいうあ\nうあいう\nうう")
    liftEffect $ quickCheck' 50 \seed -> do
      let
        board = (refill tiles.tiles (empty { size: { columns: 3, rows: 2 }, missing: [] }) { remaining: Limited 5, nextId: 0, gen: fromSeed seed }).board
        accept = contains dictionary
        spell path = case validate range board path of
          Left _ -> []
          Right found -> [ joinWith "" (map _.letter found) ]
        expected = Set.fromFoldable (Array.filter accept (everyPath >>= spell))
        viaPaths = Set.fromFoldable (paths range dictionary accept board >>= spell)
      (makeable range dictionary accept board == expected && viaPaths == expected) <?> show { seed, expected }
  where
  range = { min: 2, max: 4 }
  tiles =
    { tiles: [ { letter: "あ", weight: 1 }, { letter: "い", weight: 1 }, { letter: "う", weight: 1 } ]
    , enlarge: Object.empty
    , keyboard: []
    }

-- | 3×2 の盤面で、同じマスを使わない2〜4マスのすべての順。
everyPath :: Array Path
everyPath = grow [ [] ] >>= \one -> grow [ one ] >>= \two -> [ two ] <> (grow [ two ] >>= \three -> [ three ] <> grow [ three ])
  where
  grow before = do
    path <- before
    column <- [ 0, 1, 2 ]
    row <- [ 0, 1 ]
    if Array.elem { column, row } path then [] else [ Array.snoc path { column, row } ]

lining :: Spec Unit
lining = describe "Core.Words の一直線の並び" do
  it "横は左から右、縦は上から下に読み、空きをまたがない" do
    words (everywhere range (boardOf [ "あいう", "え.か", "きくけ" ])) `shouldEqual` [ "きくけ", "あいう", "あえき", "うかけ" ]
  it "そのマスを含む並びだけを選ぶ" do
    words (through range (boardOf [ "あいう", "えおか", "きくけ" ]) { column: 1, row: 2 }) `shouldEqual` [ "あいう", "いおく" ]
  it "最も長いものを選び、同じ長さなら先のものを選ぶ" do
    (_.word <$> longest (everywhere range (boardOf [ "あいう", "えおか" ]))) `shouldEqual` Just "えおか"
    (_.word <$> longest (everywhere range (boardOf [ "あい", "えお", "きく", "けこ" ]))) `shouldEqual` Just "あえきけ"
  where
  range = { min: 3, max: 8 }
  words = Array.nub <<< map _.word
