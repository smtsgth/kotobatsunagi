-- | 自動判定の操作。上下左右の隣の駒と入れ替え、一直線に並んだ単語を自動で消す。
-- | 落ちてきた駒や補充された駒でも単語が並べば、続けて消える(連鎖)。
module Core.Mode.Swap
  ( hint
  , neighbours
  , play
  , start
  , swapped
  , swaps
  ) where

import Prelude

import Core.Board (Board, Pos, Supply, placed, put, tileAt)
import Core.State (Event(..), Rejection(..), Setup, State, WordMade, collapse, deal, isEasy, isNew, judge, lengths)
import Core.Words (Line, everywhere, longest, through)
import Data.Array as Array
import Data.Either (Either(..), hush)
import Data.Maybe (Maybe(..), isJust)
import Data.Ord (abs)
import Data.Tuple (Tuple(..))

-- | 単語が1つも並んでおらず、作れる入れ替えが1か所以上ある盤面になるまで作り直す。
-- | 文字の設定によっては見つからないので、回数に限りを付ける。
start :: Setup -> Supply -> State
start setup supply = attempt setup.rules.dealAttempts supply
  where
  attempt :: Int -> Supply -> State
  attempt tries source =
    let
      state = deal setup source
      ready = not (isJust (found setup state)) && not (Array.null (swaps setup state))
    in
      -- 進んだ乱数を引き継ぐので、次は違う盤面になる
      if tries <= 1 || ready then state else attempt (tries - 1) state.supply

-- | 上下左右で隣り合うか。斜めは含まない。
neighbours :: Pos -> Pos -> Boolean
neighbours a b = abs (a.column - b.column) + abs (a.row - b.row) == 1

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
chain setup cleared state = case foundExcept cleared setup state of
  Nothing -> []
  Just (Tuple line made) ->
    let
      ids = map _.id (Array.mapMaybe (tileAt state.board) line.path)
      next = collapse setup made ids state
    in
      [ Cleared { made: [ made ], ids }, Settled next ] <> chain setup (Array.snoc cleared made.word) next

-- | 今の盤面に並んでいる単語のうち、次に消すもの。最も長いものを選ぶ。
found :: Setup -> State -> Maybe (Tuple Line WordMade)
found = foundExcept []

-- | cleared にある単語を除いて探す。
foundExcept :: Array String -> Setup -> State -> Maybe (Tuple Line WordMade)
foundExcept cleared setup state = do
  line <- longest (Array.filter ok (everywhere (lengths setup) state.board))
  made <- hush (judge setup state line.word)
  pure (Tuple line made)
  where
  ok line = not (Array.elem line.word cleared) && isNew setup state line.word

-- | 入れ替えると単語ができる、2つのマスの組。空になったら終わり。
swaps :: Setup -> State -> Array (Tuple Pos Pos)
swaps setup state = swapsMaking (isNew setup state) setup state

-- | 単語ができる入れ替えを1つ。やさしい語ができるものを先に選ぶ。
hint :: Setup -> State -> Maybe (Tuple Pos Pos)
hint setup state = Array.head (swapsMaking (isEasy setup state) setup state <> swaps setup state)

-- | accept が認める単語ができる入れ替え。同じ組を2度数えないよう、右と上の隣だけを見る。
swapsMaking :: (String -> Boolean) -> Setup -> State -> Array (Tuple Pos Pos)
swapsMaking accept setup state = do
  { pos } <- placed state.board
  other <- [ pos { column = pos.column + 1 }, pos { row = pos.row + 1 } ]
  if isJust (tileAt state.board other) && makes pos other then [ Tuple pos other ] else []
  where
  -- 並びが変わるのは入れ替えた2マスを通る所だけなので、そこだけを調べる
  makes a b =
    let
      board = swapped a b state.board
      ok pos = Array.any (accept <<< _.word) (through (lengths setup) board pos)
    in
      ok a || ok b
