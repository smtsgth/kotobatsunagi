-- | 指やマウスの動きを、駒の選択に直す。
-- |
-- | 前半は、画面の座標からマスを求める計算。後半は、押す、動かす、離すという動きを、
-- | なぞる操作では経路に、「隣と入替え」では入れ替えに直す処理。
-- | 画面を持たない純粋な関数だけなので、そのままテストできる。
module UI.Gesture
  ( Box
  , Frame
  , Gesture
  , Outcome
  , Point
  , Swapping
  , cancel
  , cellAt
  , cellsBetween
  , drawnArea
  , idle
  , move
  , press
  , release
  , swapMove
  , swapRelease
  , visible
  ) where

import Prelude

import Core.Board (Area, Pos, adjacent, neighbours)
import Core.Config (BoardSize)
import Core.Words (Path)
import Data.Array as Array
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.Number (sqrt)
import Data.Tuple (Tuple(..))

-- ---------------------------------------------------------- 座標とマスの対応

-- | 画面の左上を原点とする位置(px)。
type Point = { x :: Number, y :: Number }

-- | 盤面の要素の位置と幅(px)。段は下から数えるので、上端ではなく下端を持つ。マスは正方形。
type Box = { left :: Number, bottom :: Number, width :: Number }

-- | 斜めになぞりやすいよう、マスの中心から radius(マスの幅に対する比)以内だけを拾う。
-- | 角の近くは、斜めへ動く途中で通っただけの隣のマスかもしれないので無視する。
cellAt :: Number -> BoardSize -> Box -> Point -> Maybe Pos
cellAt radius size box point =
  if inside && near then Just { column, row } else Nothing
  where
  cell = box.width / Int.toNumber size.columns
  x = (point.x - box.left) / cell
  y = (box.bottom - point.y) / cell
  column = Int.floor x
  row = Int.floor y
  dx = x - Int.toNumber column - 0.5
  dy = y - Int.toNumber row - 0.5
  inside = column >= 0 && column < size.columns && row >= 0 && row < size.rows
  near = sqrt (dx * dx + dy * dy) <= radius

-- | 盤面をのせた枠の端(px)。
type Frame = { left :: Number, right :: Number, top :: Number, bottom :: Number }

-- | 枠の中に少しでも見えているマスの範囲。
visible :: BoardSize -> Box -> Frame -> Area
visible size box frame =
  { left: columnAt frame.left
  , right: columnAt frame.right
  , bottom: rowAt frame.bottom
  , top: rowAt frame.top
  }
  where
  cell = box.width / Int.toNumber size.columns
  columnAt x = clamp 0 (size.columns - 1) (Int.floor ((x - box.left) / cell))
  rowAt y = clamp 0 (size.rows - 1) (Int.floor ((box.bottom - y) / cell))

-- | 大きな盤面で、描いておくマスの範囲。seen は見えている範囲、before はこれまで描いていた範囲。
-- | 動かしている途中で端が欠けて見えないよう、spare マス外側まで描く。少し動くたびに描き直さなくて
-- | 済むよう、まだ1マス以上の余裕があれば、これまでの範囲をそのまま使う。
drawnArea :: Int -> BoardSize -> Area -> Area -> Area
drawnArea spare size before seen = if enough && not excessive then before else widened spare
  where
  widened by =
    { left: max 0 (seen.left - by)
    , right: min (size.columns - 1) (seen.right + by)
    , bottom: max 0 (seen.bottom - by)
    , top: min (size.rows - 1) (seen.top + by)
    }
  least = widened (min 1 spare)
  enough = before.left <= least.left && before.right >= least.right && before.bottom <= least.bottom && before.top >= least.top
  -- 画面が小さくなった後などに、要らないマスを描き続けない
  excessive = before.right - before.left > seen.right - seen.left + 2 * spare + 2
    || before.top - before.bottom > seen.top - seen.bottom + 2 * spare + 2

-- | from から to まで動いた間に通ったマス。
-- | 速く動かすと、ブラウザは途中の位置を知らせない。マスを飛ばさないよう、2点の間を
-- | 1マス当たり tracePointsPerCell 点の細かさでたどる。設定は ui.json にある。
cellsBetween
  :: forall r
   . { hitRadius :: Number, tracePointsPerCell :: Int | r }
  -> BoardSize
  -> Box
  -> Point
  -> Point
  -> Array Pos
cellsBetween ui size box from to = Array.mapMaybe (cellAt ui.hitRadius size box <<< at) (Array.range 1 steps)
  where
  cell = box.width / Int.toNumber size.columns
  dx = to.x - from.x
  dy = to.y - from.y
  steps = max 1 (Int.ceil (sqrt (dx * dx + dy * dy) / cell * Int.toNumber ui.tracePointsPerCell))
  at n = { x: from.x + dx * ratio, y: from.y + dy * ratio }
    where
    ratio = Int.toNumber n / Int.toNumber steps

-- -------------------------------------------------------------- なぞる操作

-- | 選択の途中の状態。
-- |
-- | - selection: 選んだマス。先に選んだものから並べる
-- | - pressed: 押したまま、まだ別の駒へ動いていない間の駒。離せばタップ、動かせばなぞり始めになる
-- | - tracing: 押したまま別の駒へ動き、なぞっている間
type Gesture = { selection :: Path, pressed :: Maybe Pos, tracing :: Boolean }

-- | 離した後の状態と、判定に出す経路。まだ選んでいる途中なら submit は Nothing。
type Outcome = { gesture :: Gesture, submit :: Maybe Path }

-- | 何も選んでいない状態。
idle :: Gesture
idle = { selection: [], pressed: Nothing, tracing: false }

-- | 途中で操作が途切れたとき。なぞっていた選択だけを捨てる。
cancel :: Gesture -> Gesture
cancel gesture
  | gesture.tracing = idle
  | otherwise = gesture { pressed = Nothing }

-- | 盤面の外(駒のない場所を含む)を押したら、選択をやめる。
press :: Maybe Pos -> Gesture -> Gesture
press Nothing _ = idle
press pressed gesture = gesture { pressed = pressed, tracing = false }

-- | 押したまま、駒の上へ動いたとき。
move :: Pos -> Gesture -> Gesture
move pos gesture = case gesture.pressed of
  Just first
    | first /= pos -> { selection: trace pos [ first ], pressed: Nothing, tracing: true }
  _
    | gesture.tracing -> gesture { selection = trace pos gesture.selection }
    | otherwise -> gesture

-- | 1つ前の駒に戻れば最後の駒を外し、隣の新しい駒なら足す。
trace :: Pos -> Path -> Path
trace pos path
  | Array.last (Array.dropEnd 1 path) == Just pos = Array.dropEnd 1 path
  | Array.elem pos path = path
  | (adjacent pos <$> Array.last path) == Just true = Array.snoc path pos
  | otherwise = path

-- | 離したとき。なぞっていれば判定に出し、動かしていなければタップとして扱う。
release :: Gesture -> Outcome
release gesture = case gesture.pressed of
  Just pos -> tap pos gesture.selection
  Nothing
    | gesture.tracing -> submit gesture.selection
    | otherwise -> { gesture, submit: Nothing }

-- | 最後の駒をもう一度タップすると判定に出す。途中の駒ならそこまで戻し、
-- | 隣の駒なら足し、離れた駒なら選び直す。
tap :: Pos -> Path -> Outcome
tap pos selection
  | Array.last selection == Just pos = submit selection
  | otherwise = { gesture: idle { selection = next }, submit: Nothing }
      where
      next = case Array.elemIndex pos selection, Array.last selection of
        Just index, _ -> Array.take (index + 1) selection
        _, Just last | adjacent last pos -> Array.snoc selection pos
        _, _ -> [ pos ]

-- | 1文字だけなら、判定せずに選択をやめる。
submit :: Path -> Outcome
submit path = { gesture: idle, submit: if Array.length path > 1 then Just path else Nothing }

-- -------------------------------------------------------- 「隣と入替え」の操作

-- | 選択は、先にタップした1つの駒だけになる。swap は、入れ替える2つのマス。
type Swapping = { gesture :: Gesture, swap :: Maybe (Tuple Pos Pos) }

-- | 押したまま上下左右の隣へ動かしたら、離すのを待たずに入れ替える。
swapMove :: Pos -> Gesture -> Swapping
swapMove pos gesture = case gesture.pressed of
  Just first | neighbours first pos -> { gesture: idle, swap: Just (Tuple first pos) }
  _ -> { gesture, swap: Nothing }

-- | 隣り合う2つの駒を順にタップしたら入れ替える。隣でなければ選び直す。
swapRelease :: Gesture -> Swapping
swapRelease gesture = case gesture.pressed, gesture.selection of
  Nothing, _ -> { gesture, swap: Nothing }
  Just pos, [ first ]
    | first == pos -> { gesture: idle, swap: Nothing }
    | neighbours first pos -> { gesture: idle, swap: Just (Tuple first pos) }
  Just pos, _ -> { gesture: idle { selection = [ pos ] }, swap: Nothing }
