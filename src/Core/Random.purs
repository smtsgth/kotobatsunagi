-- | 種から同じ列を返す乱数(xorshift32)。
-- |
-- | 標準の乱数は途中の状態を取り出せない。続きから遊んでも同じ補充になり、テストで同じ盤面を
-- | 作れるよう、状態を値として持ち回る。13、17、5 と 0x5bd1e995 は算法の一部で、調整する値ではない。
module Core.Random
  ( Gen
  , below
  , fromSeed
  , weighted
  ) where

import Prelude

import Core.Config (TileWeight)
import Data.Argonaut.Decode (class DecodeJson)
import Data.Argonaut.Encode (class EncodeJson)
import Data.Array as Array
import Data.Foldable (sum)
import Data.Int.Bits (shl, xor, zshr)
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))

-- | 乱数の今の状態。0 になると 0 しか出なくなるので、fromSeed で避ける。
newtype Gen = Gen Int

derive newtype instance Eq Gen
derive newtype instance Show Gen
derive newtype instance EncodeJson Gen
derive newtype instance DecodeJson Gen

-- | 近い種どうしの出だしが似ないよう、数回進めてから使う。
fromSeed :: Int -> Gen
fromSeed seed = advance 8 (Gen (if mixed == 0 then 1 else mixed))
  where
  mixed = seed `xor` 0x5bd1e995

  advance :: Int -> Gen -> Gen
  advance 0 gen = gen
  advance n gen = advance (n - 1) (step gen)

-- | 状態を1つ進める。
step :: Gen -> Gen
step (Gen x0) = Gen x3
  where
  x1 = x0 `xor` (x0 `shl` 13)
  x2 = x1 `xor` (x1 `zshr` 17)
  x3 = x2 `xor` (x2 `shl` 5)

-- | 0 以上 limit 未満の整数。符号を落とすために1ビットずらす。
below :: Int -> Gen -> Tuple Int Gen
below limit gen = Tuple ((x `zshr` 1) `mod` max 1 limit) next
  where
  next@(Gen x) = step gen

-- | weight に比例した確率で文字を1つ選ぶ。
weighted :: Array TileWeight -> Gen -> Tuple String Gen
weighted tiles gen = Tuple (pick roll tiles) next
  where
  Tuple roll next = below (sum (map _.weight tiles)) gen

  -- 重みの合計までの数を引き、先頭から重みを引いていって、尽きた所の文字を選ぶ
  pick :: Int -> Array TileWeight -> String
  pick rest items = case Array.uncons items of
    Nothing -> ""
    Just { head, tail }
      | rest < head.weight -> head.letter
      | otherwise -> pick (rest - head.weight) tail
