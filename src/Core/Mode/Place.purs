-- | 置く操作。空きマスに駒を置き、一直線に並んだ単語を消す。駒は落ちない。
-- |
-- | 遊び方は2通りある。どちらかは Core.Config の freeLetters で決まる。
-- |
-- | - 手持ちを置く: 配られた手持ちから1つ選んで置き(play)、補充があれば手持ちに1つ足す。
-- | - 好きな文字を置く: 手持ちはなく、好きな文字を選んで決まった数だけ置く(write)。
module Core.Mode.Place
  ( dealHand
  , hint
  , movesLeft
  , play
  , start
  , write
  ) where

import Prelude

import Core.Board (Pos, Supply, Tile, draw, drawMany, empty, gaps, letterAt, put, vacant)
import Core.Config (Amount(..), Hand(..), boardShape, freeLetters, less)
import Core.Dictionary (contains)
import Core.Random (Gen, below)
import Core.State (Event(..), Hint, Rejection(..), Setup, State, award, fresh, makes, newWords, preferEasy, reading, without)
import Core.Words (through)
import Data.Array ((!!))
import Data.Array as Array
import Data.Either (Either(..), note)
import Data.Foldable (foldl)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..))
import Foreign.Object as Object

-- | 一部のマスにだけ、単語が並ばないように駒を置く。最初の手持ちも補充の数に含めない。
-- | 好きな文字を置くときは手持ちがなく、補充の数を「あと何個置けるか」に使う。
start :: Setup -> Supply -> State
start setup supply =
  if freeLetters setup.settings then begun { supply = begun.supply { remaining = Limited limit } }
  else begun { hand = hand, supply = rest { remaining = supply.remaining } }
  where
  -- 駒を1つも置いていない盤面と、最初に置く駒の数
  blank = empty (boardShape setup.rules setup.settings)
  filled = Int.floor (Int.toNumber (Array.length (gaps blank)) * setup.rules.modes.place.filledRatio)

  -- マスを無作為な順に並べ、引いた駒を1つずつ、単語が並ばない最初のマスに置く。
  -- どこに置いても単語が並ぶ駒は使わない。最短が2文字で読む向きも多いと、
  -- 大きな盤面では、置ける数が4分の3ほどに減る
  Tuple order gen = shuffled (gaps blank) supply.gen
  Tuple tiles left = drawMany filled setup.tiles.tiles (supply { remaining = Unlimited, gen = gen })
  begun = fresh setup (foldl settleIn { board: blank, tried: Object.empty } tiles).board left

  -- 駒が増えても、単語が並ぶマスが並ばなくなることはない。文字ごとに調べ終えた所(tried)から続ける
  settleIn current tile = case order !! found of
    Just pos -> next { board = put pos (Just tile) current.board }
    Nothing -> next
    where
    found = search (fromMaybe 0 (Object.lookup tile.letter current.tried))
    next = current { tried = Object.insert tile.letter found current.tried }

    search :: Int -> Int
    search index = case order !! index of
      Just pos | not (vacant current.board pos) || makes (contains setup.dictionary) setup (letterAt current.board) pos tile.letter -> search (index + 1)
      _ -> index

  -- 好きな文字を置ける数。最初の空きマスの数から決める
  limit = Int.floor (Int.toNumber (Array.length (gaps begun.board)) * setup.rules.modes.place.lettersPerGap)
  Tuple hand rest = dealHand setup begun.supply

-- | 1人分の手持ちを配る。
dealHand :: Setup -> Supply -> Tuple (Array Tile) Supply
dealHand setup = case setup.settings.place.hand of
  Drawn count -> drawMany count setup.tiles.tiles
  OneEach -> oneEach (map _.letter setup.tiles.tiles)

-- | どの文字も1個ずつ。並びは tiles.json と同じ。
oneEach :: Array String -> Supply -> Tuple (Array Tile) Supply
oneEach letters supply = Tuple
  (Array.mapWithIndex (\index letter -> { id: supply.nextId + index, letter }) letters)
  (supply { nextId = supply.nextId + Array.length letters })

-- | 無作為に並べ替える。1つずつに乱数を付け、その小さい順にする。
shuffled :: forall a. Array a -> Gen -> Tuple (Array a) Gen
shuffled items first = Tuple (map _.item (Array.sortWith _.key numbered.done)) numbered.gen
  where
  numbered = foldl number { done: [], gen: first } items
  number { done, gen } item =
    let
      Tuple key next = below top gen
    in
      { done: Array.snoc done { key, item }, gen: next }

-- | 手持ちの駒を置く。id は手持ちの駒の番号。
play :: Setup -> State -> Int -> Pos -> Either Rejection (Array Event)
play setup state id pos = do
  tile <- note CannotPlace (Array.find (\t -> t.id == id) state.hand)
  unless (vacant state.board pos) (Left CannotPlace)
  let
    others = Array.filter (\t -> t.id /= id) state.hand
    board = put pos (Just tile) state.board
  pure $ joined setup pos case draw setup.tiles.tiles state.supply of
    Nothing -> state { board = board, hand = others }
    Just (Tuple next supply) -> state { board = board, hand = Array.snoc others next, supply = supply }

-- | 好きな文字を置く。
write :: Setup -> State -> String -> Pos -> Either Rejection (Array Event)
write setup state letter pos = do
  let known = Array.any (\tile -> tile.letter == letter) setup.tiles.tiles
  unless (known && vacant state.board pos) (Left CannotPlace)
  pure $ joined setup pos state
    { board = put pos (Just { id: state.supply.nextId, letter }) state.board
    , supply = state.supply { nextId = state.supply.nextId + 1, remaining = less state.supply.remaining }
    }

-- | pos に置いた後の出来事。置いた駒を通る単語が、いくつもの向きに並べば、すべてまとめて成り立つ。
joined :: Setup -> Pos -> State -> Array Event
joined setup pos moved = case newWords setup moved (through setup.dictionary (reading setup) moved.board pos) of
  Nothing -> [ Moved moved ]
  Just { cleared, cells } -> [ Moved moved, Cleared cleared, Settled (award cleared.made moved { board = without setup cells moved.board }) ]

-- | あと何個置けるか。0 になったら終わり。
movesLeft :: Setup -> State -> Int
movesLeft setup state = min limit (Array.length (gaps state.board))
  where
  limit = case state.supply.remaining of
    Limited count | freeLetters setup.settings -> count
    _ -> Array.length state.hand

-- | 単語ができる手を1つ、置き場所と、手持ちの駒か好きな文字で示す。
hint :: Setup -> State -> Maybe Hint
hint setup state = preferEasy setup state if freeLetters setup.settings then writing else placing
  where
  open = gaps state.board

  -- 見つかった所で探すのをやめる
  writing accept = open # Array.findMap \pos -> setup.tiles.tiles # Array.findMap \{ letter } ->
    if makes accept setup (letterAt state.board) pos letter then Just { cells: [ pos ], tile: Nothing, letter: Just letter } else Nothing

  placing accept = state.hand # Array.findMap \tile -> open # Array.findMap \pos ->
    if makes accept setup (letterAt state.board) pos tile.letter then Just { cells: [ pos ], tile: Just tile.id, letter: Nothing } else Nothing
