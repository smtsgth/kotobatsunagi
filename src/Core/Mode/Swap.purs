-- | 「隣と入替え」の操作。上下左右の隣の駒と入れ替え、一直線に並んだ単語を自動で消す。
-- | 落ちてきた駒で単語が並べば、続けて消える(連鎖)。補充の駒は、入っただけでは単語にならないように選ぶ。
module Core.Mode.Swap
  ( beside
  , countSwaps
  , foreseen
  , foretell
  , hint
  , play
  , start
  , swapped
  , swaps
  ) where

import Prelude

import Core.Board (Board, Pos, Supply, draw, empty, gaps, letterAt, neighbours, placed, put, tileAt)
import Core.Config (Amount(..), boardShape)
import Core.Dictionary (contains, letterCount)
import Core.Random (Gen, weighted)
import Core.State (Event(..), Filling, Hint, Rejection(..), Setup, State, award, collapse, dealUntil, fresh, isNew, lined, makes, newWords, points, preferEasy, reading, spent)
import Core.Words (Chained, Line, chained, changed, renewed)
import Data.Array ((!!))
import Data.Array as Array
import Data.Either (Either(..), hush)
import Data.Foldable (foldl)
import Data.Function.Uncurried (mkFn2, runFn2)
import Data.Maybe (Maybe(..), isJust)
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
fillQuietly setup open supply
  -- 尽きていれば、空きを探すまでもない
  | supply.remaining == Limited 0 = { board: open, supply }
  | otherwise = foldl fill { board: open, supply } (gaps open)
      where
      fill current pos = case draw setup.tiles.tiles current.supply of
        Nothing -> current
        Just (Tuple tile left) ->
          let
            Tuple letter gen = pick setup.rules.modes.swap.redraws tile.letter left.gen
          in
            { board: put pos (Just tile { letter = letter }) current.board, supply: left { gen = gen } }
        where
        fits = not <<< makes (contains setup.dictionary) setup (letterAt current.board) pos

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
        case chain setup state.board moved of
          [] -> Left NoWord
          events -> Right (Array.cons (Moved moved) events)

-- | 並んだ単語がなくなるか、maxChain 回になるまで、消しては落とす。いくつもの単語が並んでいれば、まとめて消す。
-- | 縦に長い盤面では、単語が消えるたびに多くの駒がずれ、放っておくと連鎖が何百回も続く。
-- | 同じ単語を何度も使える設定でも必ず止まるよう、1回の連鎖では同じ単語を1度しか消さない。
-- |
-- | before は手を打つ前の盤面。そこから変わったマスを通る並びだけを調べる。
-- | 前の連鎖を途中で止めたときに残った単語は、駒が動くまで消さない。
chain :: Setup -> Board -> State -> Array Event
chain setup before moved = go 0 [] moved (changed setup.dictionary before (reading setup) moved.board)
  where
  -- count はこれまでに消えた回数、used はこの1手で消した単語。
  -- lines は今の盤面に並んでいる単語で、使用済みや、この1手で消したものも含む。
  -- 同じ単語を何度も使えない設定では、この1手で消したものも newWords が使用済みとして除く
  go :: Int -> Array String -> State -> Array Line -> Array Event
  go count used state lines = case newWords setup state (if setup.rules.allowRepeatedWords then Array.filter (\line -> not (Array.elem line.word used)) lines else lines) of
    Just { cleared, cells } | count < setup.rules.modes.swap.maxChain ->
      let
        next = collapse (fillQuietly setup) setup cleared cells state
      in
        [ Cleared cleared, Settled next ]
          <> go (count + 1) (used <> map _.word cleared.made) next (renewed setup.dictionary before (reading setup) state.board next.board lines)
    _ -> []

-- | 2つのマスを入れ替えると、連鎖が止まるまでにできる単語。盤面を作らないので、打って確かめる(play)よりずっと速い。
-- | 駒を補充しないときだけ play と同じになる。CPU は次に入る駒を見ないので、手を比べるのに使える。
-- | 状態まで渡すと盤面を写すので、同じ状態でいくつもの手を試すときは、そこまで渡したものを使い回す。
foretell :: Setup -> State -> Pos -> Pos -> Array String
foretell setup state = \a b -> runFn2 made a b
  where
  { made } = chaining setup state

-- | 単語ができる入れ替えを打ち、連鎖が止まった後の状態。foretell と同じ計算から作るので、play よりずっと速い。
-- | 駒を残す設定か、補充があるときは、play で確かめる。
foreseen :: Setup -> State -> Pos -> Pos -> Maybe State
foreseen setup state a b =
  if setup.settings.keep || state.supply.remaining /= Limited 0 then foldl settled state <$> hush (play setup state a b)
  else if Array.null words then Nothing
  else Just (award setup { made: map scored words, ids: [] } state { board = state.board { columns = columns } })
  where
  settled before = case _ of
    Settled after -> after
    _ -> before

  { made, left } = chaining setup state
  words = runFn2 made a b
  scored word = { word, points: points setup.rules.score (letterCount word) }
  columns = Array.zipWith arrange state.board.columns (runFn2 left a b)
  -- 何も動かなかった列は、前の配列をそのまま使う
  arrange column origins = if Array.null origins then column else map (tileAt state.board) origins

-- | この状態から連鎖を見積もる下ごしらえ。
chaining :: Setup -> State -> Chained
chaining setup state = chained setup.dictionary { range, steps, most: setup.rules.modes.swap.maxChain, keep: setup.settings.keep, used: spent setup state } state.board
  where
  { range, steps } = reading setup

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

-- | 入れ替える相手になる隣のマス。同じ組を2度数えないよう、右と上だけにする。
beside :: Pos -> Array Pos
beside pos = [ pos { column = pos.column + 1 }, pos { row = pos.row + 1 } ]

-- | そのマスとの、accept が認める単語ができる入れ替え。
swapsAt :: (String -> Boolean) -> Setup -> State -> Pos -> Array (Tuple Pos Pos)
swapsAt accept setup state pos = do
  other <- beside pos
  if isJust (tileAt state.board other) && ready pos other then [ Tuple pos other ] else []
  where
  -- 並びが変わるのは入れ替えた2マスを通る所だけなので、そこだけを調べる
  ready a b = Array.any made [ { at: a, letter: second }, { at: b, letter: first } ]
    where
    -- 盤面を作り直さず、2マスだけを読み替える
    read = runFn2 (letterAt state.board)
    first = read a.column a.row
    second = read b.column b.row
    after = mkFn2 \column row ->
      if column == a.column && row == a.row then second
      else if column == b.column && row == b.row then first
      else read column row
    made { at, letter } = letter /= "" && makes accept setup after at letter
