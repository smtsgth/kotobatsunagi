-- | 置く操作。空きマスに駒を置き、一直線に並んだ単語を消す。駒は落ちない。
-- |
-- | 遊び方は2通りある。どちらかは Core.Config の freeLetters で決まる。
-- |
-- | - 補充あり: 配られた手持ちから1つ選んで置き(play)、補充から手持ちに1つ足す。
-- | - 補充なし: 手持ちはなく、好きな文字を選んで決まった数だけ置く(write)。
module Core.Mode.Place
  ( hint
  , movesLeft
  , play
  , start
  , write
  ) where

import Prelude

import Core.Board (Pos, Supply, draw, drawMany, empty, gaps, put, remove, vacant)
import Core.Config (Amount(..), boardShape, freeLetters, less)
import Core.Random (Gen, below)
import Core.State (Event(..), Hint, Rejection(..), Setup, State, award, dealUntil, fresh, lengths, lined, makes, newWord, preferEasy)
import Core.Words (through)
import Data.Array ((!!))
import Data.Array as Array
import Data.Either (Either(..), note)
import Data.Foldable (foldl)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Tuple (Tuple(..))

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

  -- 置き場所と文字を無作為に決める
  scatter source = fresh setup board left
    where
    Tuple cells gen = choose filled (gaps blank) source.gen
    Tuple tiles left = drawMany filled setup.tiles.tiles (source { gen = gen })
    board = foldl (\b (Tuple pos tile) -> put pos (Just tile) b) blank (Array.zip cells tiles)

  -- 好きな文字を置ける数。最初の空きマスの数から決める
  limit = Int.floor (Int.toNumber (Array.length (gaps begun.board)) * setup.rules.modes.place.lettersPerGap)
  begun = dealUntil setup (not <<< lined setup) scatter (supply { remaining = Unlimited })
  Tuple hand rest = drawMany setup.rules.modes.place.handSize setup.tiles.tiles begun.supply

-- | 重ならないように、count 個を無作為に選ぶ。
choose :: forall a. Int -> Array a -> Gen -> Tuple (Array a) Gen
choose count items gen
  | count <= 0 || Array.null items = Tuple [] gen
  | otherwise =
      let
        Tuple index next = below (Array.length items) gen
        Tuple others last = choose (count - 1) (fromMaybe [] (Array.deleteAt index items)) next
      in
        Tuple (maybe others (Array.cons <@> others) (items !! index)) last

-- | 手持ちの駒を置く。id は手持ちの駒の番号。
-- | 横と縦の両方に単語が並んでも、消えるのは最も長い1語だけ。
play :: Setup -> State -> Int -> Pos -> Either Rejection (Array Event)
play setup state id pos = do
  tile <- note CannotPlace (Array.find (\t -> t.id == id) state.hand)
  unless (vacant state.board pos) (Left CannotPlace)
  let
    others = Array.filter (\t -> t.id /= id) state.hand
    board = put pos (Just tile) state.board
    moved = case draw setup.tiles.tiles state.supply of
      Nothing -> state { board = board, hand = others }
      Just (Tuple next supply) -> state { board = board, hand = Array.snoc others next, supply = supply }
  pure case newWord setup moved (through (lengths setup) board pos) of
    Nothing -> [ Moved moved ]
    Just { made, ids } -> [ Moved moved, Cleared { made: [ made ], ids }, Settled (award made moved { board = remove ids board }) ]

-- | 好きな文字を置く。横と縦のそれぞれで、最も長い単語を1つずつ作れる。
write :: Setup -> State -> String -> Pos -> Either Rejection (Array Event)
write setup state letter pos = do
  let known = Array.any (\tile -> tile.letter == letter) setup.tiles.tiles
  unless (known && vacant state.board pos) (Left CannotPlace)
  let
    board = put pos (Just { id: state.supply.nextId, letter }) state.board
    moved = state { board = board, supply = state.supply { nextId = state.supply.nextId + 1, remaining = less state.supply.remaining } }
    lines = through (lengths setup) board pos
    -- 置いたマスを通る並びを、横(すべて同じ段)と縦に分ける
    { yes: across, no: down } = Array.partition (Array.all (\cell -> cell.row == pos.row) <<< _.path) lines
    found = foldl make { state: moved, made: [], ids: [] } [ across, down ]
    -- 横で作った単語は、続けて調べる縦では使用済みになる
    make current candidates = case newWord setup current.state candidates of
      Nothing -> current
      Just { made, ids } ->
        { state: award made current.state, made: Array.snoc current.made made, ids: Array.union current.ids ids }
    { made, ids } = found
  pure
    if Array.null made then [ Moved moved ]
    else [ Moved moved, Cleared { made, ids }, Settled found.state { board = remove ids board } ]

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
  writing accept = do
    pos <- gaps state.board
    { letter } <- setup.tiles.tiles
    if fits accept { id: state.supply.nextId, letter } pos then [ { cells: [ pos ], tile: Nothing, letter: Just letter } ] else []

  placing accept = do
    tile <- state.hand
    pos <- gaps state.board
    if fits accept tile pos then [ { cells: [ pos ], tile: Just tile.id, letter: Nothing } ] else []

  fits accept tile pos = makes accept setup (put pos (Just tile) state.board) pos
