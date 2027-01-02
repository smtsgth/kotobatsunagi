-- | 置く操作。空きマスに駒を置き、一直線に並んだ単語を消す。駒は落ちない。
-- |
-- | 「ずらすマス」の設定では、そのマスに置くと行か列がマスごと動き、盤面の形が変わる。
-- | 「回すマス」の設定では周りの正方形の範囲がマスごと回る。盤面の端を越える分は、反対の端へ回り込む。どちらも、動いた後の並びで単語を調べる。
-- |
-- | 遊び方は2通りある。どちらかは Core.Config の freeLetters で決まる。
-- |
-- | - 手持ちを置く: 配られた手持ちから1つ選んで置き(play)、補充があれば手持ちに1つ足す。
-- | - 好きな文字を置く: 手持ちはなく、好きな文字を選んで決まった数だけ置く(write)。
module Core.Mode.Place
  ( dealHand
  , foretell
  , hint
  , movesLeft
  , play
  , start
  , write
  ) where

import Prelude

import Core.Board (Board, Mark, Pos, Supply, Tile, Warp(..), draw, drawMany, empty, gaps, letterAt, put, turnFits, vacant, warp)
import Core.Config (Amount(..), Hand(..), TileWeight, boardShape, freeLetters, less, startingTiles)
import Core.Dictionary (contains)
import Core.Random (shuffled)
import Core.State (Event(..), Hint, Rejection(..), Setup, State, award, fresh, makes, newWords, preferEasy, reading, spent, without)
import Core.Words (changed, changedIn, landed)
import Data.Array ((!!))
import Data.Array as Array
import Data.Either (Either(..), note)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Tuple (Tuple(..))
import Foreign.Object (Object)
import Foreign.Object as Object

-- | 始めの駒を置いている途中の様子。
-- | tried は、文字ごとに、どのマスまで調べ終えたか。駒が増えても、単語が並ぶマスが並ばなくなることは
-- | ないので、同じ文字を次に置くときは、調べ終えた所から続けられる。
type Laying = { board :: Board, supply :: Supply, tried :: Object Int }

-- | 一部のマスにだけ、単語が並ばないように駒を置く。最初の手持ちも補充の数に含めない。
-- | 好きな文字を置くときは手持ちがなく、補充の数を「あと何個置けるか」に使う。
start :: Setup -> Supply -> State
start setup supply =
  if freeLetters setup.settings then begun { supply = begun.supply { remaining = Limited limit } }
  else begun { hand = hand, supply = rest { remaining = supply.remaining } }
  where
  -- 駒を1つも置いていない盤面と、最初に置く駒の数
  blank = empty (boardShape setup.rules setup.settings)
  filled = startingTiles setup.settings (Array.length (gaps blank))

  -- マスを無作為な順に並べ、その順に空きを探して駒を置く
  Tuple order gen = shuffled (gaps blank) supply.gen
  laid = lay filled (Array.filter (\{ weight } -> weight > 0) setup.tiles.tiles)
    { board: blank, supply: supply { remaining = Unlimited, gen = gen }, tried: Object.empty }
  -- 仕掛けのマスは、始めの空きマスから選ぶ
  begun = withMarks setup (fresh setup laid.board laid.supply)

  -- あと count 個の駒を、letters から1つずつ引き、単語が並ばない最初のマスに置く。
  -- どこに置いても単語が並ぶ文字は、駒が増えた後も置けないので、letters から除いて引き直す。
  -- 1回ごとに count か letters のどちらかが減るので、必ず終わる。
  -- 置ける文字が1つもなくなったら、count 個に届かなくてもやめる
  lay :: Int -> Array TileWeight -> Laying -> Laying
  lay count letters current
    | count <= 0 || Array.null letters = current
    | otherwise = case draw letters current.supply of
        Nothing -> current
        Just (Tuple tile rest) ->
          let
            found = search current.board tile.letter (fromMaybe 0 (Object.lookup tile.letter current.tried))
            next = current { supply = rest, tried = Object.insert tile.letter found current.tried }
          in
            case order !! found of
              Just pos -> lay (count - 1) letters next { board = put pos (Just tile) current.board }
              Nothing -> lay count (Array.filter (\one -> one.letter /= tile.letter) letters) next

  -- order の index 番目から先で、letter を置いても単語が並ばない、最初の空きマスの番号。なければ order の長さ
  search :: Board -> String -> Int -> Int
  search board letter index = case order !! index of
    Just pos | not (vacant board pos) || makes (contains setup.dictionary) setup (letterAt board) pos letter -> search board letter (index + 1)
    _ -> index

  -- 好きな文字を置ける数。最初の空きマスの数から決める
  limit = Int.floor (Int.toNumber (Array.length (gaps begun.board)) * setup.rules.modes.place.lettersPerGap)
  Tuple hand rest = dealHand setup begun.supply

-- | 仕掛けのマスを決める。始めの空きマスのうち、ずらすマスは shiftRatio、回すマスは rotateRatio の割合(1つ以上)。
-- | 回すマスは、回る範囲が盤面より大きくないものを使う。仕掛けを使わない設定では乱数を使わないので、
-- | 盤面や手持ちは、仕掛けがなかった頃と同じになる。
withMarks :: Setup -> State -> State
withMarks setup state = turns (shifts state)
  where
  { shift, rotate } = setup.settings
  modes = setup.rules.modes.place
  total = Int.toNumber (Array.length (gaps state.board))

  shifts = if shift then add modes.shiftRatio (\_ _ -> true) [ SlideRight, SlideDown, SlideLeft, SlideUp ] else identity
  turns = if rotate then add modes.rotateRatio fit (modes.turnSizes >>= \side -> [ TurnRight side, TurnLeft side ]) else identity

  fit kind _ = case kind of
    TurnRight side -> turnFits state.board side
    TurnLeft side -> turnFits state.board side
    _ -> true

  -- まだ仕掛けのない空きマスに足す。種類は無作為な順に並べ、そのマスに合うものを順に割り当てる
  add ratio suits kinds current = current { marks = current.marks <> Array.mapWithIndex assign chosen, supply = current.supply { gen = gen' } }
    where
    free = Array.filter (\pos -> isNothing (markAt current pos) && Array.any (\kind -> suits kind pos) kinds) (gaps current.board)
    Tuple order gen = shuffled free current.supply.gen
    Tuple mixed gen' = shuffled kinds gen
    chosen = Array.take (max 1 (Int.round (total * ratio))) order
    assign index pos =
      let
        from = index `mod` Array.length mixed
        turned = Array.drop from mixed <> Array.take from mixed
      in
        { pos, warp: fromMaybe SlideRight (Array.find (\kind -> suits kind pos) turned) }

-- | そのマスの仕掛け。
markAt :: State -> Pos -> Maybe Mark
markAt state pos = Array.find (\mark -> mark.pos == pos) state.marks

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

-- | 手持ちの駒を置く。id は手持ちの駒の番号。
play :: Setup -> State -> Int -> Pos -> Either Rejection (Array Event)
play setup state id pos = do
  tile <- note CannotPlace (Array.find (\t -> t.id == id) state.hand)
  unless (vacant state.board pos) (Left CannotPlace)
  let
    others = Array.filter (\t -> t.id /= id) state.hand
    board = put pos (Just tile) state.board
  pure $ joined setup state pos case draw setup.tiles.tiles state.supply of
    Nothing -> state { board = board, hand = others }
    Just (Tuple next supply) -> state { board = board, hand = Array.snoc others next, supply = supply }

-- | 好きな文字を置く。
write :: Setup -> State -> String -> Pos -> Either Rejection (Array Event)
write setup state letter pos = do
  let known = Array.any (\tile -> tile.letter == letter) setup.tiles.tiles
  unless (known && vacant state.board pos) (Left CannotPlace)
  pure $ joined setup state pos state
    { board = put pos (Just { id: state.supply.nextId, letter }) state.board
    , supply = state.supply { nextId = state.supply.nextId + 1, remaining = less state.supply.remaining }
    }

-- | pos に置いた後の出来事。before は置く前、placed は置いた直後の状態。
-- | 仕掛けのマスなら、置いたところを見せた後で、駒を動かす。駒が変わったマスを通る単語が、
-- | いくつもの向きに並べば、すべてまとめて成り立つ。
joined :: Setup -> State -> Pos -> State -> Array Event
joined setup before pos placed = case newWords setup moved (changed setup.dictionary before.board (reading setup) moved.board) of
  Nothing -> shown
  Just { cleared, cells } -> shown <> [ Cleared cleared, Settled (award setup cleared moved { board = without setup cells moved.board }) ]
  where
  warped = markAt before pos <#> \mark -> pulled mark placed
  moved = fromMaybe placed warped
  shown = [ Moved placed ] <> Array.fromFoldable (Moved <$> warped)

-- | 仕掛けを動かした状態。仕掛けのマスも、行や列と一緒に動く。
pulled :: Mark -> State -> State
pulled mark state = state { board = board, marks = map (\one -> one { pos = move one.pos }) state.marks }
  where
  { board, move } = warp mark state.board

-- | そのマスに letter を置くとできる単語。置いた後の盤面を作らないので、
-- | 置いて確かめる(play、write)よりずっと速い。
-- | 単語の選び方は joined と同じなので、決まりを変えるときは両方を直す。空いているマスだけを渡す。
-- | 状態、マスの順に下ごしらえをするので、いくつもの手を試すときは、そこまで渡したものを使い回す。
foretell :: Setup -> State -> Pos -> String -> Array String
foretell setup state = \pos -> case markAt state pos of
  Nothing -> still pos
  Just mark ->
    -- 仕掛けの動き方は、置く文字によらない。置く前の盤面を動かし、動いた先のマスに文字を置いたと考える。
    -- 動いただけで並ぶ単語は、どの文字でも同じなので、先に探しておく
    let
      { board, move, moved } = warp mark state.board
    in
      landing (letterAt board) (changedIn moved setup.dictionary state.board (reading setup) board) (move pos)
  where
  landing = landed setup.dictionary (reading setup) (spent setup state)
  still = landing (letterAt state.board) []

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

  predicted = foretell setup state
  -- そのマスに置くと、accept が認める単語ができるか
  able accept pos letter = case markAt state pos of
    Nothing -> makes accept setup (letterAt state.board) pos letter
    Just _ -> Array.any accept (predicted pos letter)

  -- 見つかった所で探すのをやめる
  writing accept = open # Array.findMap \pos -> setup.tiles.tiles # Array.findMap \{ letter } ->
    if able accept pos letter then Just { cells: [ pos ], tile: Nothing, letter: Just letter } else Nothing

  placing accept = state.hand # Array.findMap \tile -> open # Array.findMap \pos ->
    if able accept pos tile.letter then Just { cells: [ pos ], tile: Just tile.id, letter: Nothing } else Nothing
