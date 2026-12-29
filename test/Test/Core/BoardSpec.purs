module Test.Core.BoardSpec (spec) where

import Prelude

import Core.Board (Board, cells, edge, empty, placed, refill, remove, settle)
import Core.Config (Amount(..))
import Core.Random (below, fromSeed)
import Data.Array as Array
import Data.Foldable (and)
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..), fst)
import Effect.Class (liftEffect)
import Test.Fixture (at, boardOf, drawn, evenly)
import Test.QuickCheck ((<?>), quickCheck)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)

spec :: Spec Unit
spec = describe "Core.Board" do
  it "抜けた駒の上が真下に落ちる" do
    let board = remove [ at 1 1, at 2 1 ] (boardOf [ "さくら", "いねこ", "ぬやま" ])
    drawn board `shouldEqual` [ "さくら", "い..", "ぬやま" ]
    drawn (settle [ 1, 2 ] board) `shouldEqual` [ "さ..", "いくら", "ぬやま" ]

  it "足りない補充は、下の段から、同じ段では左の列から埋める" do
    let
      board = boardOf [ "...", "あ..", "ああ." ]
      supply = supplyOf (Limited 2) 1
      result = refill (evenly [ "い" ]) board supply
    drawn result.board `shouldEqual` [ "...", "あい.", "ああい" ]
    result.supply.remaining `shouldEqual` Limited 0

  it "駒は欠けを通り抜けて落ち、欠けには何も入らない" do
    let
      board = boardOf [ "×あ×", "い×う", "え..", "×..", "お.×" ]
      supply = supplyOf Unlimited 1
      result = refill (evenly [ "ん" ]) (settle (everyColumn board) board) supply
    drawn (settle (everyColumn board) board) `shouldEqual` [ "×.×", "い×.", "え..", "×.う", "おあ×" ]
    drawn result.board `shouldEqual` [ "×ん×", "い×ん", "えんん", "×んう", "おあ×" ]

  it "上下左右のどれかが盤面の外か欠けになるマスを、端とみなす" do
    let inner board = Array.filter (not <<< edge board) (cells board)
    inner (boardOf [ "....", "....", "....", "...." ]) `shouldEqual` [ at 1 1, at 2 1, at 1 2, at 2 2 ]
    -- 欠けに斜めで接するだけなら、端ではない。上下左右で接すると端になる
    inner (boardOf [ "...×", "....", "....", "...." ]) `shouldEqual` [ at 1 1, at 2 1, at 1 2, at 2 2 ]
    inner (boardOf [ "..×.", "....", "....", "...." ]) `shouldEqual` [ at 1 1, at 2 1, at 1 2 ]

  it "weight が 0 の文字は出ない" do
    let result = refill weights blank (supplyOf Unlimited 7)
    Array.any (\p -> p.tile.letter == "う") (placed result.board) `shouldEqual` false

  it "残った駒の順序は変わらず、補充は上限と空きの少ないほうに合う" $ liftEffect $ quickCheck \seed limit0 holes ->
    let
      limit = limit0 `mod` 40
      -- 消す番号を 0〜29 から選べるよう、0番から並べる
      full = (refill weights blank (supplyOf Unlimited seed) { nextId = 0 }).board
      gone = Array.nub (map (_ `mod` 30) (holes :: Array Int))
      left = settle (everyColumn full) (remove (_.pos <$> Array.filter (\{ tile } -> Array.elem tile.id gone) (placed full)) full)
      result = refill weights left (supplyOf (Limited limit) seed)
      expected = min limit (Array.length gone)
      kept = and (Array.zipWith (\before after -> Array.take (Array.length before) after == before) (ids left) (ids result.board))
    in
      (kept && count result.board == count left + expected && result.supply.remaining == Limited (limit - expected))
        <?> show { seed, limit, gone }

  it "乱数は範囲を守り、同じ種から同じ値になる" $ liftEffect $ quickCheck \seed limit0 ->
    let
      limit = 1 + limit0 `mod` 1000
      Tuple value _ = below limit (fromSeed seed)
    in
      (value >= 0 && value < limit && value == fst (below limit (fromSeed seed))) <?> show { seed, limit, value }

  it "乱数が片寄らない" do
    let
      draw gen n = if n == 0 then [] else case below 4 gen of Tuple value next -> Array.cons value (draw next (n - 1))
      values = draw (fromSeed 3) 2000
      counts = map (\k -> Array.length (Array.filter (_ == k) values)) [ 0, 1, 2, 3 ]
    Array.find (\n -> n < 400 || n > 600) counts `shouldEqual` Nothing
  where
  blank = empty { size: { columns: 5, rows: 6 }, missing: [] }
  -- 盤面にすでにある駒と番号が重ならないよう、100番から始める
  supplyOf remaining seed = { remaining, nextId: 100, gen: fromSeed seed }
  weights = [ { letter: "あ", weight: 2 }, { letter: "い", weight: 1 }, { letter: "う", weight: 0 } ]

-- | settle に渡す、すべての列の番号。
everyColumn :: Board -> Array Int
everyColumn board = Array.range 0 (board.size.columns - 1)

-- | 列ごとの、下から並べた駒の番号。
ids :: Board -> Array (Array Int)
ids board = map (map _.id <<< Array.catMaybes) board.columns

count :: Board -> Int
count = Array.length <<< placed
