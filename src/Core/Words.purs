-- | 盤面から単語を読み取る関数をまとめたもの。操作ごとに読み方が違う。
-- |
-- | - なぞる操作は、指が通った「経路」を検査し(validate)、作れる単語をすべて探す(makeable、paths)。
-- | - 自動判定と置く操作は、縦横の「一直線の並び」を読む(everywhere、through、longest)。
-- |
-- | 辞書にあるかどうかの最終判断は Core.State の judge が受け持ち、ここでは文字の並びだけを扱う。
module Core.Words
  ( Line
  , Path
  , PathProblem(..)
  , Range
  , everywhere
  , longest
  , makeable
  , paths
  , pathsFrom
  , through
  , validate
  ) where

import Prelude

import Core.Board (Board, Pos, Tile, adjacent, placed, tileAt)
import Core.Dictionary (Dictionary, hasPrefix)
import Data.Array as Array
import Data.Either (Either(..), note)
import Data.Foldable (and, foldl)
import Data.Maybe (Maybe(..))
import Data.Set (Set)
import Data.Set as Set
import Data.String (joinWith)
import Data.Traversable (traverse)

-- | つないだマス。先に通ったものから並べる。
type Path = Array Pos

-- | 単語とみなす長さの範囲。両端を含む。
type Range = { min :: Int, max :: Int }

-- ---------------------------------------------------------------- 経路の検査

-- | 経路が単語にならない理由。
data PathProblem
  -- | 盤面の外、欠けたマス、空きマスを通った
  = NoTile
  | SameTileTwice
  | NotAdjacent
  | TooShort
  | TooLong

derive instance Eq PathProblem

instance Show PathProblem where
  show = case _ of
    NoTile -> "NoTile"
    SameTileTwice -> "SameTileTwice"
    NotAdjacent -> "NotAdjacent"
    TooShort -> "TooShort"
    TooLong -> "TooLong"

-- | 有効な経路なら、通った駒を順に返す。
-- | 理由が2つ以上あるときは、上に書いたものを優先する。長さは、つなぎ方が正しいときだけ問題にする。
validate :: Range -> Board -> Path -> Either PathProblem (Array Tile)
validate length board path = do
  tiles <- note NoTile (traverse (tileAt board) path)
  when (Array.length (Array.nub path) /= Array.length path) (Left SameTileTwice)
  -- 経路と、1つずらした経路を組にすると、続けて通った2マスの組になる
  unless (and (Array.zipWith adjacent path (Array.drop 1 path))) (Left NotAdjacent)
  when (Array.length path < length.min) (Left TooShort)
  when (Array.length path > length.max) (Left TooLong)
  pure tiles

-- ------------------------------------------------------- つないで作れる単語の探索

-- | 見つけた単語と、そのつなぎ方。
type Found = { word :: String, path :: Path }

-- | accept が認める単語を、重複なしで集める。同じ単語を何通りにつなげても1つと数える。
makeable :: Range -> Dictionary -> (String -> Boolean) -> Board -> Set String
makeable range dictionary accept board = Set.fromFoldable (map _.word (search range dictionary accept board))

-- | accept が認める単語になる、すべてのつなぎ方。
paths :: Range -> Dictionary -> (String -> Boolean) -> Board -> Array Path
paths range dictionary accept board = map _.path (search range dictionary accept board)

-- | そのマスから始まるつなぎ方だけ。CPU が、盤面を少しずつ調べるのに使う。
pathsFrom :: Range -> Dictionary -> (String -> Boolean) -> Board -> Pos -> Array Path
pathsFrom range dictionary accept board = map _.path <<< searchFrom range dictionary accept board

-- | すべての駒から始めて、隣の駒へ1つずつ伸ばす深さ優先探索。
-- |
-- | 総当たりでは組み合わせが多すぎるので、「今の文字で始まる語」が辞書になくなった所で打ち切る。
-- | 辞書は並べ替え済みで、この確認は二分探索で済む。
search :: Range -> Dictionary -> (String -> Boolean) -> Board -> Array Found
search range dictionary accept board = placed board >>= searchFrom range dictionary accept board <<< _.pos

-- | 1つの駒から始まる分。
searchFrom :: Range -> Dictionary -> (String -> Boolean) -> Board -> Pos -> Array Found
searchFrom range dictionary accept board = extend [] ""
  where
  -- before はここまでの経路、prefix はその文字。pos を足して調べ、さらに隣へ伸ばす
  extend :: Path -> String -> Pos -> Array Found
  extend before prefix pos = case tileAt board pos of
    Nothing -> []
    Just tile ->
      let
        path = Array.snoc before pos
        word = prefix <> tile.letter
        length = Array.length path
        here = if length >= range.min && accept word then [ { word, path } ] else []
      in
        if Array.elem pos before || not (hasPrefix dictionary word) then []
        else if length >= range.max then here
        else here <> (around pos >>= extend path word)

-- | 周りの8マス。盤面の外も含むので、使う側が tileAt で確かめる。
around :: Pos -> Array Pos
around pos = do
  column <- [ pos.column - 1, pos.column, pos.column + 1 ]
  row <- [ pos.row - 1, pos.row, pos.row + 1 ]
  if column == pos.column && row == pos.row then [] else [ { column, row } ]

-- ------------------------------------------------------------- 一直線の並び

-- | 縦か横の一直線に、途切れず並んだ文字。横は左から右、縦は上から下に読む。
type Line = { word :: String, path :: Array Pos }

-- | 盤面全体の並び。横を先に下の段から、次に縦を左の列から並べる。
everywhere :: Range -> Board -> Array Line
everywhere range board =
  (Array.range 0 (board.size.rows - 1) >>= rowLines range board)
    <> (Array.range 0 (board.size.columns - 1) >>= columnLines range board)

-- | そのマスを含む並び。駒を1つ動かした後は、盤面全体の代わりにここだけを調べればよい。
through :: Range -> Board -> Pos -> Array Line
through range board pos =
  Array.filter (\line -> Array.elem pos line.path)
    (rowLines range board pos.row <> columnLines range board pos.column)

rowLines :: Range -> Board -> Int -> Array Line
rowLines range board row = windows range board do
  column <- Array.range 0 (board.size.columns - 1)
  pure { column, row }

-- | 段は下から数えるので、上から読むために大きいほうから並べる。
columnLines :: Range -> Board -> Int -> Array Line
columnLines range board column = windows range board do
  row <- Array.range (board.size.rows - 1) 0
  pure { column, row }

-- | 一直線のマスから、長さが範囲に入り、駒が途切れずに続く部分をすべて取り出す。
-- | 「さくら」が並んでいれば、範囲によっては「さく」や「くら」も含む。
windows :: Range -> Board -> Array Pos -> Array Line
windows range board cells = do
  start <- Array.range 0 (Array.length cells - 1)
  let longestHere = min range.max (Array.length cells - start)
  -- Array.range は上下が逆だと逆順に数えるので、短すぎるときは先に除く
  if longestHere < range.min then []
  else do
    length <- Array.range range.min longestHere
    let path = Array.slice start (start + length) cells
    case traverse (tileAt board) path of
      Nothing -> []
      Just tiles -> [ { word: joinWith "" (map _.letter tiles), path } ]

-- | 最も長いもの。同じ長さなら先に並んでいるもの。
longest :: Array Line -> Maybe Line
longest = foldl better Nothing
  where
  better best line = case best of
    Just current | Array.length current.path >= Array.length line.path -> best
    _ -> Just line
