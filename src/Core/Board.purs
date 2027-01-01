-- | 盤面と、駒の削除、落下、補充。どのマスも空きにできる。
-- |
-- | 「空き」は駒が入っていないマス、「欠け」は盤面の形にないマスのこと。
module Core.Board
  ( Area
  , Board
  , module Config
  , Letters
  , Placed
  , Mark
  , Supply
  , Tile
  , Warp(..)
  , Warped
  , adjacent
  , cells
  , cellsIn
  , crossings
  , draw
  , drawMany
  , empty
  , exists
  , gaps
  , letterAt
  , neighbours
  , placed
  , placedIn
  , present
  , put
  , reframe
  , refill
  , remove
  , settle
  , turnArea
  , turnFits
  , warp
  , warpName
  , tileAt
  , vacant
  , whole
  ) where

import Prelude

import Core.Config (Amount(..), BoardShape, BoardSize, Pos, TileWeight, less)
import Core.Config (Pos) as Config
import Core.Random (Gen, weighted)
import Data.Argonaut.Decode (class DecodeJson, JsonDecodeError(..), decodeJson)
import Data.Argonaut.Encode (class EncodeJson, encodeJson)
import Data.Array ((!!))
import Data.Array as Array
import Data.Either (note)
import Data.Int as Int
import Data.Foldable (foldl)
import Data.Function.Uncurried (Fn2, mkFn2)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.Ord (abs)
import Data.Set as Set
import Data.String (Pattern(..), split)
import Data.Tuple (Tuple(..))
import Partial.Unsafe (unsafePartial)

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
tileAt board { column, row } = case board.columns !! column of
  Just tiles | Just tile <- tiles !! row -> tile
  _ -> Nothing

-- | 列と段から文字を読む関数。駒がなければ空の文字列。単語を探す計算(Words.js)が、盤面を読むのに使う。
type Letters = Fn2 Int Int String

-- | 盤面を読む関数。1手ごとに何万回も使うので、範囲を確かめたら、途中の値を作らずに読む。
letterAt :: Board -> Letters
letterAt { size, columns } = mkFn2 \column row ->
  if column < 0 || column >= size.columns || row < 0 || row >= size.rows then ""
  else case unsafePartial (Array.unsafeIndex (Array.unsafeIndex columns column) row) of
    Just { letter } -> letter
    Nothing -> ""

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
  | otherwise = Array.filter (present board) (crossings area)

-- | 範囲の中のすべてのマス。欠けも含む。並びは cells と同じ。
crossings :: Area -> Array Pos
crossings { left, right, bottom, top } = across (Array.range bottom top) (Array.range left right)

-- | 段と列の組み合わせ。下の段から、同じ段では左の列から並べる。
across :: Array Int -> Array Int -> Array Pos
across rows columns = rows >>= \row -> columns <#> \column -> { column, row }

-- | 欠けていないマスか。盤面を渡したときに集合を作るので、続けて調べるときは盤面まで渡したものを使い回す。
present :: Board -> Pos -> Boolean
present { size, missing } = if Array.null missing then const true else \pos -> not (Set.member (number pos) lacking)
  where
  lacking = Set.fromFoldable (map number missing)
  number { column, row } = row * size.columns + column

-- | 盤面にあるすべての駒。並びは cells と同じ。
placed :: Board -> Array Placed
placed board = placedIn (whole board.size) board

-- | 範囲の中の駒。
placedIn :: Area -> Board -> Array Placed
placedIn area board
  | area.left > area.right || area.bottom > area.top = []
  -- 欠けたマスには駒がないので、tileAt だけで除ける
  | otherwise = Array.mapMaybe (\pos -> { tile: _, pos } <$> tileAt board pos) (crossings area)

-- | 空いているマス。並びは cells と同じ。空きのない列は飛ばす。
gaps :: Board -> Array Pos
gaps board =
  if Array.null open then []
  else Array.filter (\pos -> isNothing (tileAt board pos) && there pos) (across (Array.range 0 (board.size.rows - 1)) open)
  where
  there = present board
  open = Array.catMaybes (Array.mapWithIndex (\column tiles -> if Array.any isNothing tiles then Just column else Nothing) board.columns)

-- | マスの駒を消して空きにする。まだ落とさない。
remove :: Array Pos -> Board -> Board
remove gone board = foldl (\rest pos -> put pos Nothing rest) board gone

-- | 番号の列だけ、上の駒を真下に落とす。途中の欠けは通り抜け、空きは上に集まる。
-- | 広い盤面では、ほとんどの列は何も落ちないので、駒を消した列だけを渡す。
settle :: Array Int -> Board -> Board
settle indexes board = board { columns = foldl (\columns index -> fromMaybe columns (Array.modifyAt index (fall index) columns)) board.columns indexes }
  where
  fall column tiles =
    -- 欠けのない列は、下に詰めて残りを空きにするだけ
    if Array.null lacking then standing <> Array.replicate (board.size.rows - Array.length standing) Nothing
    else (foldl land { rest: standing, landed: [] } (Array.range 0 (board.size.rows - 1))).landed
    where
    standing = Array.filter isJust tiles
    lacking = _.row <$> Array.filter (\pos -> pos.column == column) board.missing
    -- 下の段から順に、欠けていないマスへ残りの駒を1つずつ入れる
    land { rest, landed } row
      | not (Array.elem row lacking) = { rest: Array.drop 1 rest, landed: Array.snoc landed (join (Array.head rest)) }
      | otherwise = { rest, landed: Array.snoc landed Nothing }

-- | 仕掛けのマスに置くと起きること。
-- |
-- | - SlideRight など: そのマスを通る行か列が、マスごと、その向きに1マスずれる(段は下から数えるので、上は row が増える向き)
-- | - TurnRight、TurnLeft: そのマスのまわりの正方形の範囲が、マスごと右回りか左回りに90°回る。数は1辺のマスの数
data Warp = SlideRight | SlideLeft | SlideUp | SlideDown | TurnRight Int | TurnLeft Int

derive instance Eq Warp

instance Show Warp where
  show = warpName

-- | 保存と CSS のクラスで使う名前。回すマスの大きさは含まない。
warpName :: Warp -> String
warpName = case _ of
  SlideRight -> "right"
  SlideLeft -> "left"
  SlideUp -> "up"
  SlideDown -> "down"
  TurnRight _ -> "clockwise"
  TurnLeft _ -> "counterclockwise"

-- | 保存する形。回すマスは「clockwise-4」のように、大きさを後ろに付ける。
instance EncodeJson Warp where
  encodeJson kind = encodeJson case kind of
    TurnRight side -> warpName kind <> "-" <> show side
    TurnLeft side -> warpName kind <> "-" <> show side
    _ -> warpName kind

instance DecodeJson Warp where
  decodeJson json = do
    text <- decodeJson json
    let
      parts = split (Pattern "-") text
      -- 大きさを付ける前の保存は、3×3だった
      side = fromMaybe 3 (parts !! 1 >>= Int.fromString)
    note (UnexpectedValue json)
      (Array.find (\one -> Just (warpName one) == Array.head parts) [ SlideRight, SlideLeft, SlideUp, SlideDown, TurnRight side, TurnLeft side ])

-- | 仕掛けのマス。pos に駒を置くと warp が起きる。
type Mark = { pos :: Pos, warp :: Warp }

-- | 仕掛けを動かした結果。
-- |
-- | - board: 動いた後の盤面
-- | - move: 前の盤面のマスが、動いた後にどこへ行くか。仕掛けのマスを一緒に動かすのに使う
-- | - offset: 左や下へはみ出すと盤面の番号がずれる。ずれていないマスの番号に足す数
type Warped = { board :: Board, move :: Pos -> Pos, offset :: Pos }

-- | 仕掛けを動かす。行、列、正方形の範囲が、駒もマスも欠けもまとめて動く。
-- | はみ出せば盤面が広がり、端の行や列にマスがなくなれば縮む。どのマスもない所は欠けになる。
warp :: Mark -> Board -> Warped
warp { pos, warp: kind } board =
  { board: foldl (\next { to, tile } -> put to tile next) blanked squares, move, offset }
  where
  -- 1つのマスの行き先(盤面の番号をずらす前)
  shifted at = case kind of
    SlideRight | at.row == pos.row -> at { column = at.column + 1 }
    SlideLeft | at.row == pos.row -> at { column = at.column - 1 }
    SlideUp | at.column == pos.column -> at { row = at.row + 1 }
    SlideDown | at.column == pos.column -> at { row = at.row - 1 }
    -- 範囲の左下を (0, 0) とすると、右回りは (x, y) が (y, 端 - x) へ移る
    TurnRight side -> turned side \x y -> { x: y, y: side - 1 - x }
    TurnLeft side -> turned side \x y -> { x: side - 1 - y, y: x }
    _ -> at
    where
    turned side rotate =
      let
        area = turnArea side pos
      in
        if at.column < area.left || at.column > area.right || at.row < area.bottom || at.row > area.top then at
        else
          let
            to = rotate (at.column - area.left) (at.row - area.bottom)
          in
            { column: area.left + to.x, row: area.bottom + to.y }

  old = cells board
  new = map shifted old
  least part = foldl min top (map part new)
  most part = foldl max (-top) (map part new)
  -- どのマスの番号よりも大きい数
  top = board.size.columns + board.size.rows
  offset = { column: -(least _.column), row: -(least _.row) }
  move at = let to = shifted at in { column: to.column + offset.column, row: to.row + offset.row }
  size = { columns: most _.column + offset.column + 1, rows: most _.row + offset.row + 1 }
  squares = old <#> \at -> { to: move at, tile: tileAt board at }
  taken = Set.fromFoldable (map (number <<< _.to) squares)
  number at = at.row * size.columns + at.column
  missing = Array.filter (\at -> not (Set.member (number at) taken)) (crossings (whole size))
  blanked = empty { size, missing }

-- | pos の回すマスが回す、1辺 side マスの範囲。3×3なら pos が中心。
-- | 2×2と4×4は真ん中のマスがないので、pos は中心のすぐ左下になる。
turnArea :: Int -> Pos -> Area
turnArea side { column, row } = { left, right: left + side - 1, bottom, top: bottom + side - 1 }
  where
  left = column - (side - 1) / 2
  bottom = row - (side - 1) / 2

-- | 範囲が盤面の中に収まるか。回すマスは、始めに収まる所にだけ作る。
turnFits :: Board -> Int -> Pos -> Boolean
turnFits { size } side pos =
  let
    area = turnArea side pos
  in
    area.left >= 0 && area.bottom >= 0 && area.right < size.columns && area.top < size.rows

-- | before の駒を、マスの番号を offset だけずらして、like と同じ形の盤面に写す。
-- | 盤面の番号がずれた前後で、駒が動いたマスを比べるのに使う。
reframe :: Pos -> Board -> Board -> Board
reframe offset like before
  | offset == { column: 0, row: 0 } && like.size == before.size = before
  | otherwise = like
      { columns = Array.range 0 (like.size.columns - 1) <#> \column ->
          Array.range 0 (like.size.rows - 1) <#> \row -> tileAt before { column: column - offset.column, row: row - offset.row }
      }

-- | 駒を1個引く。補充が尽きていれば Nothing。
draw :: Array TileWeight -> Supply -> Maybe (Tuple Tile Supply)
draw weights = \supply -> case supply.remaining of
  Limited 0 -> Nothing
  _ ->
    let
      Tuple letter gen = pick supply.gen
    in
      Just (Tuple { id: supply.nextId, letter } { remaining: less supply.remaining, nextId: supply.nextId + 1, gen })
  where
  pick = weighted weights

-- | count 個を続けて引く。補充が尽きたら、引けた分だけを返す。
drawMany :: Int -> Array TileWeight -> Supply -> Tuple (Array Tile) Supply
drawMany count weights supply = foldl add (Tuple [] supply) (Array.replicate count unit)
  where
  next = draw weights
  add drawn@(Tuple tiles rest) _ = case next rest of
    Nothing -> drawn
    Just (Tuple tile left) -> Tuple (Array.snoc tiles tile) left

-- | 空いたマスを、下の段から、同じ段では左の列から埋める。
refill :: Array TileWeight -> Board -> Supply -> { board :: Board, supply :: Supply }
refill weights board supply
  -- 尽きていれば、空きを探すまでもない
  | supply.remaining == Limited 0 = { board, supply }
  | otherwise = { board: foldl fill board (Array.zip targets tiles), supply: left }
      where
      targets = gaps board
      Tuple tiles left = drawMany (Array.length targets) weights supply
      fill state (Tuple pos tile) = put pos (Just tile) state
