-- | 自動判定の操作。上下左右の隣の駒と入れ替え、一直線に並んだ単語を自動で消す。
-- | 落ちてきた駒や補充された駒でも単語が並べば、続けて消える(連鎖)。
module Core.Mode.Swap
  ( hint
  , play
  , start
  , swapped
  , swaps
  ) where

import Prelude

import Core.Board (Board, Pos, Supply, neighbours, placed, put, tileAt)
import Core.State (Event(..), Hint, Rejection(..), Setup, State, collapse, deal, dealUntil, isNew, lengths, lined, makes, newWord, preferEasy)
import Core.Words (everywhere)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), isJust)
import Data.Tuple (Tuple(..))

-- | 単語が1つも並んでおらず、作れる入れ替えが1か所以上ある盤面になるまで作り直す。
start :: Setup -> Supply -> State
start setup = dealUntil setup (\state -> not (lined setup state) && not (Array.null (swaps setup state))) (deal setup)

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
        case chain setup [] moved of
          [] -> Left NoWord
          events -> Right (Array.cons (Moved moved) events)

-- | 並んだ単語がなくなるまで、1つずつ消す。
-- | 同じ単語を何度も使える設定でも必ず止まるよう、1回の連鎖では同じ単語を1度しか消さない。
chain :: Setup -> Array String -> State -> Array Event
chain setup cleared state = case found of
  Nothing -> []
  Just { made, ids } ->
    let
      next = collapse setup made ids state
    in
      [ Cleared { made: [ made ], ids }, Settled next ] <> chain setup (Array.snoc cleared made.word) next
  where
  -- 今の盤面に並んでいる単語のうち、次に消すもの。最も長いものを選ぶ
  found = newWord setup state (Array.filter (\line -> not (Array.elem line.word cleared)) (everywhere (lengths setup) state.board))

-- | 入れ替えると単語ができる、2つのマスの組。空になったら終わり。
swaps :: Setup -> State -> Array (Tuple Pos Pos)
swaps setup state = swapsMaking (isNew setup state) setup state

-- | 単語ができる入れ替えを1つ、2つのマスで示す。
hint :: Setup -> State -> Maybe Hint
hint setup state = preferEasy setup state (\accept -> swapsMaking accept setup state)
  <#> \(Tuple a b) -> { cells: [ a, b ], tile: Nothing, letter: Nothing }

-- | accept が認める単語ができる入れ替え。同じ組を2度数えないよう、右と上の隣だけを見る。
swapsMaking :: (String -> Boolean) -> Setup -> State -> Array (Tuple Pos Pos)
swapsMaking accept setup state = do
  { pos } <- placed state.board
  other <- [ pos { column = pos.column + 1 }, pos { row = pos.row + 1 } ]
  if isJust (tileAt state.board other) && ready pos other then [ Tuple pos other ] else []
  where
  -- 並びが変わるのは入れ替えた2マスを通る所だけなので、そこだけを調べる
  ready a b = Array.any (makes accept setup (swapped a b state.board)) [ a, b ]
