-- | 経路の検査、作れる単語の探索、一直線の並びのテスト。
module Test.Core.WordsSpec (spec) where

import Prelude

import Core.Board (Board, empty, letterAt, placed, put, refill, tileAt)
import Core.Config (Amount(..), Directions(..))
import Core.Dictionary (Dictionary, contains, parse)
import Core.Mode.Swap (swapped)
import Core.Random (fromSeed)
import Core.Words (Line, Path, PathProblem(..), Reading, changed, everywhere, firstPath, growing, makeable, paths, renewed, spelled, steps, through, together, validate)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), maybe)
import Data.Set as Set
import Data.String (joinWith)
import Data.Traversable (traverse)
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
    dictionary <- known
    words (everywhere dictionary straight (boardOf [ "あいう", "え.か", "きくけ" ])) `shouldEqual` [ "きくけ", "あいう", "あえき", "うかけ" ]
  it "そのマスを含む並びだけを選ぶ" do
    dictionary <- known
    words (through dictionary straight (boardOf [ "あいう", "えおか", "きくけ" ]) { column: 1, row: 2 }) `shouldEqual` [ "あいう", "いおく" ]
  it "設定に合わせて、斜めと逆向きにも読む" do
    dictionary <- known
    let center directions = words (through dictionary { range, steps: steps directions } (boardOf [ "あいう", "えおか", "きくけ" ]) (at 1 1))
    center Straight `shouldEqual` [ "えおか", "いおく" ]
    center Diagonal `shouldEqual` [ "えおか", "いおく", "あおけ", "きおう" ]
    center AllWays `shouldEqual` [ "えおか", "いおく", "あおけ", "きおう", "かおえ", "くおい", "けおあ", "うおき" ]
  it "辞書にある並びを、総当たりと同じ順に、1つも漏らさず読む" do
    dictionary <- failLeft (parse tiles "ああ\nあい\nあいう\nいいあ\nいいあう\nうう\nううう\nうううう")
    liftEffect $ quickCheck' 100 \seed -> do
      let
        size = { columns: 7, rows: 6 }
        reading = { range: { min: 2, max: 4 }, steps: steps AllWays }
        board = (refill tiles.tiles (empty { size, missing: [ at 4 4 ] }) { remaining: Limited 38, nextId: 0, gen: fromSeed seed }).board
        expected = bruteForce dictionary reading board
        -- そのマスを通る単語は、置く前に調べても(spelled)同じになる
        pos = at 3 2
        crossing = Array.filter (Array.elem pos <<< _.path) expected
        letter = maybe "う" _.letter (tileAt board pos)
        placed' = put pos (Just { id: 99, letter }) board
      ( everywhere dictionary reading board == expected
          && through dictionary reading board pos == crossing
          && Array.sort (spelled dictionary reading (letterAt board) pos letter) == Array.sort (map _.word (through dictionary reading placed' pos))
      ) <?> show { seed, expected }
  it "動いた駒を含む単語だけを、全体から探したときと同じ順に読む" do
    dictionary <- failLeft (parse tiles "あいう\nいいあ\nいいあう\nううう")
    liftEffect $ quickCheck' 200 \seed -> do
      let
        before = (refill tiles.tiles (empty { size: { columns: 12, rows: 11 }, missing: [ at 4 4 ] }) { remaining: Unlimited, nextId: 0, gen: fromSeed seed }).board
        after = swapped (at 1 2) (at 9 7) before
        expected = Array.filter (Array.any (\pos -> pos == at 1 2 || pos == at 9 7) <<< _.path) (everywhere dictionary all after)
        -- さらに2組を入れ替える。片方は元の場所に戻す
        last = swapped (at 1 2) (at 9 7) (swapped (at 3 3) (at 3 4) after)
        next = renewed dictionary before all after last expected
        again = changed dictionary before all last
      ( changed dictionary before all after == expected
          && Array.length next == Array.length again
          && Array.all (Array.elem <@> again) next
          && together next == together again
      ) <?> show { seed, expected }
  it "置くと単語の始まりになり、続きも置ける並びの長さを、向きごとに足す" do
    dictionary <- known
    let seeds rows = growing dictionary (steps Straight) (boardOf rows)
    -- 横は「あい」の右が空き、縦は「いお」の下が空き
    seeds [ "あ..", ".お.", "..." ] (at 1 2) "い" `shouldEqual` 4
    -- 縦は下が盤面の外で、続きを置けない
    seeds [ "あ..", ".お." ] (at 1 1) "い" `shouldEqual` 2
    seeds [ "あ.う", "..." ] (at 1 1) "い" `shouldEqual` 0
    seeds [ "あ..", "..." ] (at 1 1) "か" `shouldEqual` 0
    seeds [ "...", "..." ] (at 1 1) "あ" `shouldEqual` 0
    -- 右から左へ「あい」と読み、左が空き
    growing dictionary (steps AllWays) (boardOf [ "..あ" ]) (at 1 0) "い" `shouldEqual` 2
  it "長いものから選び、同じ向きで駒を共有する短いものと、同じ単語の2つ目を除く" do
    dictionary <- known
    let
      chosen ways board = map _.word (together (everywhere dictionary { range: { min: 2, max: 8 }, steps: ways } (boardOf board)))
    chosen (steps Straight) [ "あいう", "え.." ] `shouldEqual` [ "あいう", "あえ" ]
    chosen (steps Straight) [ "あい.あい" ] `shouldEqual` [ "あい" ]
    chosen (steps AllWays) [ "あいう" ] `shouldEqual` [ "あいう", "ういあ" ]
  where
  range = { min: 3, max: 8 }
  straight = { range, steps: steps Straight }
  all = { range, steps: steps AllWays }
  words = Array.nub <<< map _.word
  tiles = tilesOf [ "あ", "い", "う" ]
  -- 「あいえ」のように、盤面にない語も混ぜておく
  known = failLeft
    ( parse (tilesOf [ "あ", "い", "う", "え", "お", "か", "き", "く", "け", "こ" ])
        (joinWith "\n" (Array.sort [ "あい", "いう", "あえ", "あいう", "あいえ", "ういあ", "あえき", "いおく", "うかけ", "えおか", "きくけ", "あおけ", "きおう", "かおえ", "くおい", "けおあ", "うおき" ]))
    )

-- | 打ち切りなしで、すべてのマスから、すべての向きと長さを試す。並べる順は everywhere と同じ。
bruteForce :: Dictionary -> Reading -> Board -> Array Line
bruteForce dictionary { range, steps: ways } board = do
  step <- ways
  let
    track pos = pos.row * step.column - pos.column * step.row
    along pos = pos.column * step.column + pos.row * step.row
  start <- Array.sortWith (\pos -> [ track pos, along pos ]) (map _.pos (placed board))
  length <- Array.range range.min range.max
  let path = Array.range 0 (length - 1) <#> \n -> { column: start.column + step.column * n, row: start.row + step.row * n }
  case joinWith "" <<< map _.letter <$> traverse (tileAt board) path of
    Just word | contains dictionary word -> [ { word, path, step } ]
    _ -> []
