-- | 種から同じ列を返す乱数(xorshift32)。
-- |
-- | 標準の乱数は途中の状態を取り出せない。続きから遊んでも同じ補充になり、テストで同じ盤面を
-- | 作れるよう、状態を値として持ち回る。計算に使う数は src/constants.json にある。算法の一部で、
-- | 調整する値ではない。変えると、保存してあるプレイの続きの補充も変わる。
module Core.Random
  ( Gen
  , below
  , fromSeed
  , rolls
  , shuffled
  , weighted
  ) where

import Prelude

import Core.Bundled (constants)
import Core.Config (TileWeight)
import Data.Argonaut.Decode (class DecodeJson)
import Data.Argonaut.Encode (class EncodeJson)
import Data.Array ((!!))
import Data.Array as Array
import Data.Foldable (sum)
import Data.Int.Bits (shl, xor, zshr)
import Data.Maybe (Maybe(..), maybe)
import Data.Tuple (Tuple(..))

-- | 乱数の今の状態。0 になると 0 しか出なくなるので、fromSeed で避ける。
newtype Gen = Gen Int

derive newtype instance Eq Gen
derive newtype instance Show Gen
derive newtype instance EncodeJson Gen
derive newtype instance DecodeJson Gen

-- | 近い種どうしの出だしが似ないよう、数回進めてから使う。
fromSeed :: Int -> Gen
fromSeed seed = advance constants.random.warmUp (Gen (if mixed == 0 then 1 else mixed))
  where
  mixed = seed `xor` constants.random.scramble

  advance :: Int -> Gen -> Gen
  advance 0 gen = gen
  advance n gen = advance (n - 1) (step gen)

-- | 状態を1つ進める。
step :: Gen -> Gen
step (Gen x0) = Gen x3
  where
  { shifts } = constants.random
  x1 = x0 `xor` (x0 `shl` shifts.first)
  x2 = x1 `xor` (x1 `zshr` shifts.second)
  x3 = x2 `xor` (x2 `shl` shifts.third)

-- | 0 以上 limit 未満の整数。符号を落とすために1ビットずらす。
below :: Int -> Gen -> Tuple Int Gen
below limit gen = Tuple ((x `zshr` 1) `mod` max 1 limit) next
  where
  next@(Gen x) = step gen

-- | 1つずつに、limit 未満の乱数を付ける。gen は、すべてに付け終えた後の乱数。
rolls :: forall a. Int -> Gen -> Array a -> { items :: Array { roll :: Int, item :: a }, gen :: Gen }
rolls limit gen items =
  { items: Array.zipWith (\{ roll } item -> { roll, item }) drawn items, gen: maybe gen _.gen (Array.last drawn) }
  where
  drawn = Array.scanl (\before _ -> let Tuple roll next = below limit before.gen in { roll, gen: next }) { roll: 0, gen } items

-- | 並びを無作為に入れ替える。1つずつに乱数を付け、その小さい順にするので、広い盤面でも速い。
shuffled :: forall a. Array a -> Gen -> Tuple (Array a) Gen
shuffled items gen = Tuple (map _.item (Array.sortWith _.roll rolled.items)) rolled.gen
  where
  rolled = rolls top gen items

-- | weight に比例した確率で文字を1つ選ぶ。重みの合計は tiles を渡したときに1度だけ計算するので、
-- | 続けて選ぶときは、tiles まで渡したものを使い回す。
weighted :: Array TileWeight -> Gen -> Tuple String Gen
weighted tiles = \gen -> let Tuple roll next = below total gen in Tuple (pick roll 0) next
  where
  total = sum (map _.weight tiles)

  -- 重みの合計までの数を引き、先頭から重みを引いていって、尽きた所の文字を選ぶ
  pick :: Int -> Int -> String
  pick rest index = case tiles !! index of
    Nothing -> ""
    Just { letter, weight }
      | rest < weight -> letter
      | otherwise -> pick (rest - weight) (index + 1)
