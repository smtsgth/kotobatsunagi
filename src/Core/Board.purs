-- | 盤面と、駒の削除、落下、補充。どのマスも空きにできる。
-- |
-- | 「空き」は駒が入っていないマス、「欠け」は盤面の形にないマスのこと。
module Core.Board
  ( Area
  , Board
  , module Config
  , Placed
  , Supply
  , Tile
  , adjacent
  , cells
  , cellsIn
  , draw
  , drawMany
  , empty
  , exists
  , gaps
  , neighbours
  , placed
  , placedIn
  , put
  , refill
  , remove
  , settle
  , tileAt
  , vacant
  , whole
  ) where

import Prelude

import Core.Config (Amount(..), BoardShape, BoardSize, Pos, TileWeight, less)
import Core.Config (Pos) as Config
import Core.Random (Gen, weighted)
import Data.Array ((!!))
import Data.Array as Array
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Ord (abs)
import Data.Set as Set
import Data.Tuple (Tuple(..))

-- | 文字の駒。id は1回のプレイの中で重ならず、画面が同じ駒の動きを追うのに使う。
type Tile = { id :: Int, letter :: String }

-- | 盤面にある駒と、その場所。
type Placed = { tile :: Tile, pos :: Pos }

-- | 列ごとに、マスを下から上へ並べる。欠けも Nothing で場所を取る。
type Board = { size :: BoardSize, missing :: Array Pos, columns :: Array (Array (Maybe Tile)) }

-- | これから出てくる駒の元。remaining は残りの数、nextId は次の駒の番号、gen は文字を決める乱数。
type Supply = { remaining :: Amount, nextId :: Int, gen :: Gen }

-- | 上下左右で隣り合うか。斜めは含まない。
neighbours :: Pos -> Pos -> Boolean
neighbours a b = abs (a.column - b.column) + abs (a.row - b.row) == 1

-- | 縦、横、斜めの8方向で隣り合うか。同じマスは隣とみなさない。
adjacent :: Pos -> Pos -> Boolean
adjacent a b = a /= b && abs (a.column - b.column) <= 1 && abs (a.row - b.row) <= 1

-- | 駒が1つもない盤面。
empty :: BoardShape -> Board
empty { size, missing } = { size, missing, columns: Array.replicate size.columns (Array.replicate size.rows Nothing) }

-- | 盤面の中にあり、欠けていないマスか。
exists :: Board -> Pos -> Boolean
exists { size, missing } pos =
  pos.column >= 0 && pos.column < size.columns && pos.row >= 0 && pos.row < size.rows && not (Array.elem pos missing)

-- | そのマスの駒。盤面の外、欠け、空きなら Nothing。
tileAt :: Board -> Pos -> Maybe Tile
tileAt board pos = join (board.columns !! pos.column >>= (_ !! pos.row))

-- | 駒を置ける、空いているマスか。
vacant :: Board -> Pos -> Boolean
vacant board pos = exists board pos && isNothing (tileAt board pos)

-- | そのマスを、渡した駒か空きにする。盤面の外なら何もしない。
put :: Pos -> Maybe Tile -> Board -> Board
put pos tile board = board
  { columns = fromMaybe board.columns
      (Array.modifyAt pos.column (\column -> fromMaybe column (Array.updateAt pos.row tile column)) board.columns)
  }

-- | 下の段から、同じ段では左の列から並べた、欠けていないすべてのマス。
cells :: Board -> Array Pos
cells board = cellsIn (whole board.size) board

-- | マスの範囲。left と right は列、bottom と top は段で、どれも端を含む。
type Area = { left :: Int, right :: Int, bottom :: Int, top :: Int }

-- | 盤面の全体。
whole :: BoardSize -> Area
whole { columns, rows } = { left: 0, right: columns - 1, bottom: 0, top: rows - 1 }

-- | 範囲の中の、欠けていないマス。並びは cells と同じ。
-- | 大きな盤面では欠けも多いので、1マスごとに一覧を端から探さず、集合に直してから調べる。
cellsIn :: Area -> Board -> Array Pos
cellsIn area board
  | area.left > area.right || area.bottom > area.top = []
  | otherwise =
      Array.filter present do
        row <- Array.range area.bottom area.top
        column <- Array.range area.left area.right
        pure { column, row }
      where
      present = if Array.null board.missing then const true else \pos -> not (Set.member (number pos) lacking)
      lacking = Set.fromFoldable (map number board.missing)
      number { column, row } = row * board.size.columns + column

-- | 盤面にあるすべての駒。並びは cells と同じ。
placed :: Board -> Array Placed
placed board = placedIn (whole board.size) board

-- | 範囲の中の駒。
placedIn :: Area -> Board -> Array Placed
placedIn area board = Array.mapMaybe (\pos -> { tile: _, pos } <$> tileAt board pos) (cellsIn area board)

-- | 空いているマス。並びは cells と同じ。
gaps :: Board -> Array Pos
gaps board = Array.filter (isNothing <<< tileAt board) (cells board)

-- | 番号の駒を消して空きにする。まだ落とさない。
remove :: Array Int -> Board -> Board
remove ids board = board { columns = map (map (_ >>= keep)) board.columns }
  where
  keep tile = if Array.elem tile.id ids then Nothing else Just tile

-- | 上の駒を真下に落とす。途中の欠けは通り抜け、空きは上に集まる。
settle :: Board -> Board
settle board = board { columns = Array.mapWithIndex fall board.columns }
  where
  fall column tiles = (foldl land { rest: Array.catMaybes tiles, landed: [] } (Array.range 0 (board.size.rows - 1))).landed
    where
    lacking = _.row <$> Array.filter (\pos -> pos.column == column) board.missing
    -- 下の段から順に、欠けていないマスへ残りの駒を1つずつ入れる
    land { rest, landed } row
      | not (Array.elem row lacking) = { rest: Array.drop 1 rest, landed: Array.snoc landed (Array.head rest) }
      | otherwise = { rest, landed: Array.snoc landed Nothing }

-- | 駒を1個引く。補充が尽きていれば Nothing。
draw :: Array TileWeight -> Supply -> Maybe (Tuple Tile Supply)
draw weights supply = case supply.remaining of
  Limited 0 -> Nothing
  _ -> Just (Tuple { id: supply.nextId, letter } { remaining: less supply.remaining, nextId: supply.nextId + 1, gen })
  where
  Tuple letter gen = weighted weights supply.gen

-- | count 個を続けて引く。補充が尽きたら、引けた分だけを返す。
drawMany :: Int -> Array TileWeight -> Supply -> Tuple (Array Tile) Supply
drawMany count weights supply = foldl add (Tuple [] supply) (Array.replicate count unit)
  where
  add drawn@(Tuple tiles rest) _ = case draw weights rest of
    Nothing -> drawn
    Just (Tuple tile left) -> Tuple (Array.snoc tiles tile) left

-- | 空いたマスを、下の段から、同じ段では左の列から埋める。
refill :: Array TileWeight -> Board -> Supply -> { board :: Board, supply :: Supply }
refill weights board supply = { board: foldl fill board (Array.zip targets tiles), supply: left }
  where
  targets = gaps board
  Tuple tiles left = drawMany (Array.length targets) weights supply
  fill state (Tuple pos tile) = put pos (Just tile) state
