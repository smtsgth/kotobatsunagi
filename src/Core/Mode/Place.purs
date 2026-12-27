-- | 置く操作。空きマスに駒を置き、一直線に並んだ単語を消す。駒は落ちない。
-- |
-- | 遊び方は2通りある。どちらかは Core.Config の freeLetters で決まる。
-- |
-- | - 補充あり: 配られた手持ちから1つ選んで置き(play)、補充から手持ちに1つ足す。
-- | - 補充なし: 手持ちはなく、好きな文字を選んで決まった数だけ置く(write)。
module Core.Mode.Place
  ( hint
  , hintLetter
  , movesLeft
  , play
  , start
  , write
  ) where

import Prelude

import Core.Board (Board, Pos, Supply, draw, drawMany, empty, exists, gaps, put, remove, tileAt)
import Core.Config (Amount(..), boardShape, freeLetters)
import Core.Random (Gen, below)
import Core.State (Event(..), Rejection(..), Setup, State, award, fresh, isEasy, isNew, judge, lengths)
import Core.Words (everywhere, longest, through)
import Data.Array ((!!))
import Data.Array as Array
import Data.Either (Either(..), hush, note)
import Data.Foldable (foldl)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Tuple (Tuple(..))

-- | 一部のマスにだけ、単語が並ばないように駒を置く。最初の手持ちも補充の数に含めない。
-- | 文字の設定によっては並びを避けられないので、回数に限りを付ける。
-- | 好きな文字を置くときは手持ちがなく、補充の数を「あと何個置けるか」に使う。
start :: Setup -> Supply -> State
start setup supply =
  if freeLetters setup.settings then begun { supply = begun.supply { remaining = Limited limit } }
  else begun { hand = hand, supply = rest { remaining = supply.remaining } }
  where
  -- 駒を1つも置いていない盤面と、最初に置く駒の数
  blank = empty (boardShape setup.rules setup.settings)
  filled = Int.floor (Int.toNumber (Array.length (gaps blank)) * setup.rules.modes.place.filledRatio)

  -- 置き場所と文字を選び直しながら、単語が並ばない盤面を探す
  attempt :: Int -> Supply -> State
  attempt tries source =
    let
      Tuple cells gen = choose filled (gaps blank) source.gen
      Tuple tiles left = drawMany filled setup.tiles.tiles (source { gen = gen })
      board = foldl (\b (Tuple pos tile) -> put pos (Just tile) b) blank (Array.zip cells tiles)
    in
      if tries <= 1 || not (Array.any (isWord board) (everywhere (lengths setup) board)) then fresh setup board left
      else attempt (tries - 1) left

  isWord :: forall r. Board -> { word :: String | r } -> Boolean
  isWord board line = isNew setup (fresh setup board supply) line.word

  -- 好きな文字を置ける数。最初の空きマスの数から決める
  limit = Int.floor (Int.toNumber (Array.length (gaps begun.board)) * setup.rules.modes.place.lettersPerGap)
  begun = attempt setup.rules.dealAttempts (supply { remaining = Unlimited })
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
  when (isJust (tileAt state.board pos) || not (exists state.board pos)) (Left CannotPlace)
  let
    others = Array.filter (\t -> t.id /= id) state.hand
    board = put pos (Just tile) state.board
    moved = case draw setup.tiles.tiles state.supply of
      Nothing -> state { board = board, hand = others }
      Just (Tuple next supply) -> state { board = board, hand = Array.snoc others next, supply = supply }
  pure case longest (Array.filter (isNew setup state <<< _.word) (through (lengths setup) board pos)) of
    Nothing -> [ Moved moved ]
    Just line -> case judge setup state line.word of
      Left _ -> [ Moved moved ]
      Right made ->
        let
          ids = map _.id (Array.mapMaybe (tileAt board) line.path)
        in
          [ Moved moved, Cleared { made: [ made ], ids }, Settled (award made moved { board = remove ids board }) ]

-- | 好きな文字を置く。横と縦のそれぞれで、最も長い単語を1つずつ作れる。
write :: Setup -> State -> String -> Pos -> Either Rejection (Array Event)
write setup state letter pos = do
  let known = Array.any (\tile -> tile.letter == letter) setup.tiles.tiles
  when (not known || isJust (tileAt state.board pos) || not (exists state.board pos)) (Left CannotPlace)
  let
    board = put pos (Just { id: state.supply.nextId, letter }) state.board
    remaining = case state.supply.remaining of
      Limited count -> Limited (max 0 (count - 1))
      Unlimited -> Unlimited
    moved = state { board = board, supply = state.supply { nextId = state.supply.nextId + 1, remaining = remaining } }
    lines = through (lengths setup) board pos
    -- 置いたマスを通る並びを、横(すべて同じ段)と縦に分ける
    { yes: across, no: down } = Array.partition (Array.all (\cell -> cell.row == pos.row) <<< _.path) lines
    found = foldl make { state: moved, made: [], ids: [] } [ across, down ]
    -- 横で作った単語は、続けて調べる縦では使用済みになる
    make current candidates = fromMaybe current do
      line <- longest (Array.filter (isNew setup current.state <<< _.word) candidates)
      made <- hush (judge setup current.state line.word)
      pure
        { state: award made current.state
        , made: Array.snoc current.made made
        , ids: Array.union current.ids (map _.id (Array.mapMaybe (tileAt board) line.path))
        }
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

-- | 単語ができる、手持ちの駒の番号と置き場所。やさしい語ができるものを先に選ぶ。
hint :: Setup -> State -> Maybe (Tuple Int Pos)
hint setup state = Array.head (making (isEasy setup state) <> making (isNew setup state))
  where
  making accept = do
    tile <- state.hand
    pos <- gaps state.board
    let board = put pos (Just tile) state.board
    if Array.any (accept <<< _.word) (through (lengths setup) board pos) then [ Tuple tile.id pos ] else []

-- | 単語ができる、文字と置き場所。やさしい語ができるものを先に選ぶ。
hintLetter :: Setup -> State -> Maybe (Tuple String Pos)
hintLetter setup state = case Array.head (making (isEasy setup state)) of
  Nothing -> Array.head (making (isNew setup state))
  found -> found
  where
  -- すべての空きマスにすべての文字を試すので時間がかかる。やさしい語があれば、2度目は調べない
  making accept = do
    pos <- gaps state.board
    { letter } <- setup.tiles.tiles
    let board = put pos (Just { id: state.supply.nextId, letter }) state.board
    if Array.any (accept <<< _.word) (through (lengths setup) board pos) then [ Tuple letter pos ] else []
