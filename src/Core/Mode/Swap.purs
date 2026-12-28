-- | 「隣と入替え」の操作。上下左右の隣の駒と入れ替え、一直線に並んだ単語を自動で消す。
-- | 落ちてきた駒で単語が並べば、続けて消える(連鎖)。補充の駒は、入っただけでは単語にならないように選ぶ。
module Core.Mode.Swap
  ( countSwaps
  , hint
  , play
  , start
  , swapped
  , swaps
  ) where

import Prelude

import Core.Board (Board, Pos, Supply, draw, empty, gaps, neighbours, placed, put, tileAt)
import Core.Config (Amount(..), boardShape)
import Core.Dictionary (contains)
import Core.Random (Gen, weighted)
import Core.State (Event(..), Filling, Hint, Rejection(..), Setup, State, collapse, dealUntil, fresh, isNew, lined, makes, newWords, preferEasy, reading)
import Core.Words (changed)
import Data.Array ((!!))
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.Tuple (Tuple(..))

-- | 単語が1つも並んでおらず、作れる入れ替えが1か所以上ある盤面になるまで作り直す。
start :: Setup -> Supply -> State
start setup = dealUntil setup (\state -> not (lined setup state) && isJust (firstSwap (isNew setup state) setup state)) (scatter setup)

-- | すべてのマスに、単語が並ばないように駒を置く。最初の駒は、補充の数に含めない。
-- | すべて置いてから確かめると、大きな盤面では必ずどこかに単語が並び、いつまでも決まらない。
scatter :: Setup -> Supply -> State
scatter setup supply = fresh setup filled.board (filled.supply { remaining = supply.remaining })
  where
  filled = fillQuietly setup (empty (boardShape setup.rules setup.settings)) (supply { remaining = Unlimited })

-- | 空いたマスを、下の段の左から順に埋める。単語が並ぶ駒が出たら、並ばない文字の中から引き直す。
-- | 補充にも使う。読む向きが多いと、入った駒だけで次々に単語が並び、1、2手で補充を使い切ってしまうため。
fillQuietly :: Setup -> Filling
fillQuietly setup open supply = foldl fill { board: open, supply } (gaps open)
  where
  fill current pos = case draw setup.tiles.tiles current.supply of
    Nothing -> current
    Just (Tuple tile left) ->
      let
        Tuple letter gen = pick setup.rules.modes.swap.redraws tile.letter left.gen
      in
        { board: put pos (Just tile { letter = letter }) current.board, supply: left { gen = gen } }
    where
    fits = not <<< makes (contains setup.dictionary) setup current.board pos

    -- 並ばない文字をすべて調べるのは遅いので、先に何度か引き直してみる
    pick :: Int -> String -> Gen -> Tuple String Gen
    pick tries letter gen
      | fits letter = Tuple letter gen
      | tries > 0 = let Tuple other next = weighted setup.tiles.tiles gen in pick (tries - 1) other next
      | otherwise = case Array.filter (fits <<< _.letter) setup.tiles.tiles of
          -- どの文字でも単語が並ぶなら、そのまま置く
          [] -> Tuple letter gen
          others -> weighted others gen

-- | 2つのマスの駒を入れ替えた盤面。
swapped :: Pos -> Pos -> Board -> Board
swapped a b board = put a (tileAt board b) (put b (tileAt board a) board)

-- | 入れ替えて単語ができれば、連鎖が止まるまでの出来事を返す。できなければ入れ替えない。
play :: Setup -> State -> Pos -> Pos -> Either Rejection (Array Event)
play setup state a b
  | not (neighbours a b && isJust (tileAt state.board a) && isJust (tileAt state.board b)) = Left NotNeighbours
  | otherwise =
      let
        moved = state { board = swapped a b state.board }
      in
        case chain setup state.board 0 [] moved of
          [] -> Left NoWord
          events -> Right (Array.cons (Moved moved) events)

-- | 並んだ単語がなくなるか、maxChain 回になるまで、消しては落とす。いくつもの単語が並んでいれば、まとめて消す。
-- | 縦に長い盤面では、単語が消えるたびに多くの駒がずれ、放っておくと連鎖が何百回も続く。
-- | 同じ単語を何度も使える設定でも必ず止まるよう、1回の連鎖では同じ単語を1度しか消さない。
-- |
-- | before は手を打つ前の盤面。そこから変わったマスを通る並びだけを調べる。
-- | 前の連鎖を途中で止めたときに残った単語は、駒が動くまで消さない。
-- | count はこれまでに消えた回数、used はこの1手で消した単語。
chain :: Setup -> Board -> Int -> Array String -> State -> Array Event
chain setup before count used state = case found of
  Just cleared | count < setup.rules.modes.swap.maxChain ->
    let
      next = collapse (fillQuietly setup) setup cleared state
    in
      [ Cleared cleared, Settled next ] <> chain setup before (count + 1) (used <> map _.word cleared.made) next
  _ -> []
  where
  -- 今の盤面に並んでいる単語のうち、次に消すもの
  found = newWords setup state (Array.filter (\line -> not (Array.elem line.word used)) (changed setup.dictionary before (reading setup) state.board))

-- | 入れ替えると単語ができる、2つのマスの組。
swaps :: Setup -> State -> Array (Tuple Pos Pos)
swaps setup state = placed state.board >>= (swapsAt (isNew setup state) setup state <<< _.pos)

-- | 入れ替えの数。0 になったら終わり。countLimit を超えたら、そこで数えるのをやめる。
countSwaps :: Setup -> State -> Int
countSwaps setup state = go 0 0
  where
  tiles = placed state.board
  go index count = case tiles !! index of
    Just { pos } | count <= setup.rules.countLimit -> go (index + 1) (count + Array.length (swapsAt (isNew setup state) setup state pos))
    _ -> count

-- | accept が認める単語ができる、最初の入れ替え。見つかった所で探すのをやめる。
firstSwap :: (String -> Boolean) -> Setup -> State -> Maybe (Tuple Pos Pos)
firstSwap accept setup state = Array.findMap (Array.head <<< swapsAt accept setup state <<< _.pos) (placed state.board)

-- | 単語ができる入れ替えを1つ、2つのマスで示す。
hint :: Setup -> State -> Maybe Hint
hint setup state = preferEasy setup state (\accept -> firstSwap accept setup state)
  <#> \(Tuple a b) -> { cells: [ a, b ], tile: Nothing, letter: Nothing }

-- | そのマスとの、accept が認める単語ができる入れ替え。同じ組を2度数えないよう、右と上の隣だけを見る。
swapsAt :: (String -> Boolean) -> Setup -> State -> Pos -> Array (Tuple Pos Pos)
swapsAt accept setup state pos = do
  other <- [ pos { column = pos.column + 1 }, pos { row = pos.row + 1 } ]
  if isJust (tileAt state.board other) && ready pos other then [ Tuple pos other ] else []
  where
  -- 並びが変わるのは入れ替えた2マスを通る所だけなので、そこだけを調べる
  ready a b = Array.any made [ a, b ]
    where
    after = swapped a b state.board
    made at = maybe false (makes accept setup after at <<< _.letter) (tileAt after at)
