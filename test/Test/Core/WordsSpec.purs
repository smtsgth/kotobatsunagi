-- | 経路の検査、作れる単語の探索、一直線の並びのテスト。
module Test.Core.WordsSpec (spec) where

import Prelude

import Core.Board (empty, put, refill)
import Core.Config (Amount(..), Directions(..))
import Core.Dictionary (contains, hasPrefix, parse)
import Core.Mode.Swap (swapped)
import Core.Random (fromSeed)
import Core.Words (Path, PathProblem(..), changed, everywhere, firstPath, makeable, paths, spells, steps, through, together, validate)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.String (joinWith)
import Effect.Class (liftEffect)
import Test.Fixture (at, boardOf, failLeft, tilesOf)
import Test.QuickCheck ((<?>), quickCheck')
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
        first = firstPath range dictionary accept board
        viaPaths = Set.fromFoldable (paths range dictionary accept board >>= spell)
      (makeable 1000 range dictionary accept board == expected && viaPaths == expected && first == Array.head (paths range dictionary accept board)) <?> show { seed, expected }

  it "上限を超えたら、残りの駒を調べずに数えるのをやめる" do
    dictionary <- failLeft (parse tiles "ああ\nあい\nいあ\nいい")
    let count limit = Set.size (makeable limit { min: 2, max: 2 } dictionary (contains dictionary) (boardOf [ "ああああああ", "ああいいああ" ]))
    count 0 `shouldEqual` 1
    count 9 `shouldEqual` 4
  where
  range = { min: 2, max: 4 }
  tiles = tilesOf [ "あ", "い", "う" ]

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
    words (everywhere (const true) straight (boardOf [ "あいう", "え.か", "きくけ" ])) `shouldEqual` [ "きくけ", "あいう", "あえき", "うかけ" ]
  it "そのマスを含む並びだけを選ぶ" do
    words (through straight (boardOf [ "あいう", "えおか", "きくけ" ]) { column: 1, row: 2 }) `shouldEqual` [ "あいう", "いおく" ]
  it "設定に合わせて、斜めと逆向きにも読む" do
    let
      board = boardOf [ "あいう", "えおか", "きくけ" ]
      center directions = words (through { range, steps: steps directions } board (at 1 1))
    center Straight `shouldEqual` [ "えおか", "いおく" ]
    center Diagonal `shouldEqual` [ "えおか", "いおく", "あおけ", "きおう" ]
    center AllWays `shouldEqual` [ "えおか", "いおく", "あおけ", "きおう", "かおえ", "くおい", "けおあ", "うおき" ]
    -- 角のマスを通るのは、3つの直線だけ
    Array.length (words (through { range, steps: steps AllWays } board (at 0 0))) `shouldEqual` 6
  it "置く前に調べても、置いた後の並びから探しても、単語があるかは一致する" do
    let tiles = tilesOf [ "あ", "い", "う" ]
    dictionary <- failLeft (parse tiles "ああいう\nあう\nいいう\nううあ")
    liftEffect $ quickCheck' 100 \seed ->
      let
        board = (refill tiles.tiles (empty { size: { columns: 6, rows: 5 }, missing: [ at 1 1 ] }) { remaining: Limited 26, nextId: 0, gen: fromSeed seed }).board
        reading = { range: { min: 2, max: 4 }, steps: steps AllWays }
        after = put (at 3 2) (Just { id: 99, letter: "う" }) board
        known = contains dictionary
      in
        spells (hasPrefix dictionary) known reading board (at 3 2) "う" == Array.any (known <<< _.word) (through reading after (at 3 2)) <?> show seed
  it "入れ替えた駒を含む単語だけを、全体から探したときと同じ順に読む" do
    let tiles = tilesOf [ "あ", "い", "う" ]
    dictionary <- failLeft (parse tiles "あいう\nいいあ\nいいあう\nううう")
    liftEffect $ quickCheck' 200 \seed -> do
      let
        before = (refill tiles.tiles (empty { size: { columns: 12, rows: 11 }, missing: [ at 4 4 ] }) { remaining: Unlimited, nextId: 0, gen: fromSeed seed }).board
        after = swapped (at 1 2) (at 9 7) before
        known = Array.filter (contains dictionary <<< _.word)
        expected = Array.filter (Array.any (\pos -> pos == at 1 2 || pos == at 9 7) <<< _.path) (known (everywhere (const true) all after))
      (known (changed dictionary before all after) == expected) <?> show { seed, expected }
  it "長いものから選び、同じ向きで駒を共有する短いものと、同じ単語の2つ目を除く" do
    let chosen board = map _.word (together (everywhere (const true) straight { range { min = 2 } } (boardOf board)))
    chosen [ "あいう", "え.." ] `shouldEqual` [ "あいう", "あえ" ]
    chosen [ "あい.あい" ] `shouldEqual` [ "あい" ]
    map _.word (together (everywhere (const true) all (boardOf [ "あいう" ]))) `shouldEqual` [ "あいう", "ういあ" ]
  where
  range = { min: 3, max: 8 }
  straight = { range, steps: steps Straight }
  all = { range, steps: steps AllWays }
  words = Array.nub <<< map _.word
