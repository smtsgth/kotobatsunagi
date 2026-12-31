-- | CPU の考え方。Core.Versus の Thought の値に従って、1手を選ぶ。
-- |
-- | 考える順は次のとおり。どの段も、画面を止めないよう少しずつ(step ごとに)進められる。
-- |
-- | 1. 見渡す(survey): マスを無作為な順に調べ、知っている単語ができる手を集める
-- | 2. 見落とす(notice): 気づかなかった手を除き、好みで点を付け、上位だけを残す
-- | 3. 先を読む(look、foresee): その手の後に、ほかの人と自分が取れる点を見積もる
-- | 4. 決める(decide): 気まぐれ、うっかり、手加減を加えて選ぶ
-- |
-- | パスなしの対戦で、知っている単語では打てる手がないときは、すべての単語を使って考え直す(rethink)。
-- |
-- | 人が知りえないこと(これから入る駒、ほかの人の手持ち)は使わない。
module Core.Cpu
  ( Candidate
  , Mind
  , Stage
  , Thinking
  , View
  , begin
  , hasten
  , mindOf
  , pauseMs
  , step
  , think
  ) where

import Prelude

import Core.Board (Pos, crossings, gaps, letterAt, placed, present, tileAt, whole)
import Core.Config (Amount(..), TileWeight, freeLetters, inMs, letters)
import Core.Config as Config
import Core.Dictionary (Dictionary, letterCount, only, places, words)
import Core.Game (Move(..))
import Core.Game as Game
import Core.Match (Match, Player, current, left)
import Core.Random (Gen, below, fromSeed, rolls, shuffled)
import Core.Mode.Swap (beside, foretell)
import Core.State (Setup, State, isNew, lengths, points, reading)
import Core.Versus (Limits, Thought)
import Core.Words (Found, growing, searchFrom, spelled)
import Data.Array ((!!))
import Data.Array as Array
import Data.Either (Either(..), either)
import Data.Foldable (foldl, maximum, maximumBy, minimum, minimumBy, sum)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Number as Number
import Data.Ord (abs)
import Data.Ord.Down (Down(..))
import Data.Set as Set
import Data.Tuple (Tuple(..), fst, snd)
import Foreign.Object (Object)
import Foreign.Object as Object

-- | CPU の頭の中。1回の対戦の間は変わらない。
type Mind =
  { thought :: Thought
  -- | dictionary を、この CPU の知っている単語だけにしたもの
  , setup :: Setup
  -- | すべての単語。パスなしの対戦で、手が見つからないときだけ使う。使った後は Nothing
  , whole :: Maybe Dictionary
  -- | 文字ごとの珍しさ。0 が最もよく出る文字、1 に近いほど珍しい
  , rarity :: Object Number
  }

-- | 知っている単語を決める。同じ種なら、いつも同じ単語を知っている。
mindOf :: Setup -> Int -> Thought -> Mind
mindOf setup seed thought =
  { thought, setup: setup { dictionary = only known setup.dictionary }, whole: Just setup.dictionary, rarity: rarityOf setup.tiles.tiles }
  where
  -- 約10万語を調べるので、くじの結果だけで決まる語では、長さや、やさしい語かどうかを調べない
  known index word =
    if roll >= most then false
    else if not (fits (letterCount word)) then false
    else roll < least || roll < (if fromMaybe false (easy !! index) then thought.easyWords else thought.vocabulary)
    where
    roll = if sure then 0 else fst (below 100 (fromSeed (seed + index)))
  -- 一覧の位置ごとの、やさしい語か。1語ずつ集合から探すより速い
  easy = Array.updateAtIndices (places setup.dictionary (Set.toUnfoldable setup.easy) <#> \index -> Tuple index true)
    (Array.replicate (Array.length (words setup.dictionary)) false)
  least = min thought.easyWords thought.vocabulary
  most = max thought.easyWords thought.vocabulary
  fits count = count >= thought.shortest && count <= thought.longest
  -- すべての単語を知っているなら、くじは要らない
  sure = least >= 100

-- | 出やすさから、文字ごとの珍しさを決める。
rarityOf :: Array TileWeight -> Object Number
rarityOf tiles = Object.fromFoldable (tiles <#> \{ letter, weight } -> Tuple letter (1.0 - Int.toNumber weight / most))
  where
  most = Int.toNumber (max 1 (fromMaybe 1 (maximum (map _.weight tiles))))

-- | 打てる手。打った後の状態は大きく、先を読む手にしか要らないので、持たずに played で作る。
type Candidate =
  { move :: Move
  , gain :: Int
  -- | この手で作る単語
  , words :: Array String
  -- | 触れるマス
  , cells :: Array Pos
  -- | 単語を作らずに置く手が、単語の始まりになっている長さ
  , growth :: Int
  , value :: Number
  }

-- | 考えている途中。step で1つずつ進める。
type Thinking =
  { mind :: Mind
  , view :: View
  , limits :: Limits
  , gen :: Gen
  -- | まだ調べていないマスと、少なくともあと何マス調べるか
  , spots :: Array Pos
  , quota :: Int
  -- | 1つのマスからできる手を調べる関数。盤面の下ごしらえを1度で済ませるため、作ったものを持っておく
  , explore :: Pos -> Array Candidate
  , found :: Array Candidate
  , stage :: Stage
  }

-- | 考えている段。1と2の間が Surveying、3の間が Weighing になる。
data Stage
  = Surveying
  -- | これから先を読む手、読んでいる途中の手、読み終えた手
  | Weighing (Array Candidate) (Maybe Reading) (Array Candidate)

-- | 先を読んでいる途中。広い盤面では1手を読むのに時間がかかるので、マスごとに区切る。
type Reading =
  { candidate :: Candidate
  -- | 何手先を読んでいるか。1なら次の人の手
  , ply :: Int
  , plies :: Int
  -- | その手を打つ前の状態
  , state :: State
  -- | まだ調べていないマスと、これまでで最も点の高い手
  , spots :: Array Pos
  , best :: Maybe Reply
  -- | 1つのマスからできる手を調べる関数。explore と同じ理由で持っておく
  , consider :: Pos -> Array Reply
  }

-- | 先読みで比べる手。点と、打った後の状態を作る関数だけを持つ。
type Reply = { gain :: Number, after :: Unit -> State }

-- | CPU から見た勝負の様子。
type View =
  { state :: State
  , match :: Match
  , me :: Int
  , score :: Int
  -- | ほかの人の最高点
  , rival :: Int
  , turns :: Int
  -- | 終盤か。補充が尽きたか、好きな文字を置ける数が残り少ないとき
  , closing :: Boolean
  -- | 欠けていないマスか。盤面の形は対戦の間は変わらない
  , there :: Pos -> Boolean
  , chances :: Array { letter :: String, chance :: Number }
  }

-- ------------------------------------------------------------- 考える順

-- | 番の人として考え始める。
begin :: Limits -> Mind -> State -> Match -> Thinking
begin limits mind state match =
  { mind, view, limits, gen, spots, quota, explore: survey mind view.state, found: [], stage: Surveying }
  where
  player = current match
  view =
    { state: blind mind.setup state
    , match
    , me: match.turn
    , score: maybe 0 _.score player
    , rival: fromMaybe 0 (maximum (map _.score (others match)))
    , turns: maybe 0 _.turns player
    , closing: case state.supply.remaining of
        Limited count | freeLetters mind.setup.settings -> count <= limits.closingTurns * Array.length match.players
        remaining -> remaining == Limited 0
    , there: present state.board
    , chances: chancesOf mind.setup state
    }
  Tuple spots gen = shuffled (spotsOf mind.setup state) match.gen
  -- 疲れるほど、見渡す広さが減る。全く見なくなることはない
  sight = max 1 (mind.thought.sight - mind.thought.fatigue * view.turns)
  quota = clamp 1 limits.surveySpots (Int.ceil (Int.toNumber (Array.length spots * sight) / 100.0))

-- | 番の人を除いた参加者。
others :: Match -> Array Player
others match = fromMaybe match.players (Array.deleteAt match.turn match.players)

-- | これから入る駒を見ないよう、補充を空にした状態。好きな文字を置くときは、残りの数だけなので変えない。
blind :: Setup -> State -> State
blind setup state
  | freeLetters setup.settings = state
  | otherwise = state { supply = state.supply { remaining = Limited 0 } }

-- | 考えを1つ進める。決まれば、手(打てる手がなければ Nothing)と、進んだ乱数を返す。
step :: Thinking -> Either Thinking (Tuple (Maybe Move) Gen)
step now = case now.stage of
  Surveying -> case Array.uncons now.spots of
    -- 決めた広さを見ても何も見つからなければ、見つかるまで続ける
    Just { head, tail } | now.quota > 0 || Array.null now.found -> Left now
      { spots = tail, quota = now.quota - 1, found = now.found <> now.explore head }
    _ -> Left (notice now)
  Weighing waiting (Just reading) ready -> Left (weigh waiting ready (foresee now reading))
  Weighing waiting Nothing ready -> case Array.uncons waiting of
    Just { head, tail } -> Left (weigh tail ready (look now head))
    Nothing -> settled now (decide now ready)
  where
  weigh waiting ready reading = now
    { stage = case reading of
        Left further -> Weighing waiting (Just further) ready
        Right candidate -> Weighing waiting Nothing (Array.snoc ready candidate)
    }

-- | 決めた手で終えるか、もう一度考えるか。
settled :: Thinking -> Tuple (Maybe Move) Gen -> Either Thinking (Tuple (Maybe Move) Gen)
settled now decided@(Tuple move gen) = case move of
  Nothing | Just again <- rethink now gen -> Left again
  _ -> Right decided

-- | 手が見つからなかった後、すべての単語を使って始めから考え直す。
-- | パスありの対戦なら考え直さず、パスする。考え直すのは1度だけ。
rethink :: Thinking -> Gen -> Maybe Thinking
rethink { mind, limits, view } gen
  | view.match.versus.passing = Nothing
  | otherwise = mind.whole <#> \dictionary ->
      begin limits mind { setup = mind.setup { dictionary = dictionary }, whole = Nothing } view.state view.match { gen = gen }

-- | 計算の時間が尽きたとき。残りを調べずに、ここまでで決める。
-- | パスなしの対戦では手を出さずに終われないので、時間が過ぎても、1つ見つかるところまでは調べる。
hasten :: Thinking -> Tuple (Maybe Move) Gen
hasten late = either hasten identity $ settled now case now.stage of
  Surveying -> finish (notice now)
  Weighing _ _ _ -> finish now
  where
  now = if late.view.match.versus.passing then late else firstFound late

  firstFound thinking = case thinking.stage of
    Surveying | Array.null thinking.found, Left further <- step thinking -> firstFound further
    _ -> thinking

  finish thinking = case thinking.stage of
    -- 先を読んだ手と読んでいない手は比べられないので、読み終えた手があれば、その中から選ぶ
    Weighing waiting reading ready -> decide thinking
      if Array.null ready then maybe waiting (\{ candidate } -> Array.cons candidate waiting) reading else ready
    Surveying -> Tuple Nothing thinking.gen

-- | 途中で止めずに、最後まで考える。
think :: Thinking -> Tuple (Maybe Move) Gen
think now = either think identity (step now)

-- | 考えているように見せる時間。計算が先に終わっても、ここまで待つ。
-- | 残り時間が少なくなると、hurry の割合だけ早める。どちらの境目も limits で決まる。
pauseMs :: Limits -> Mind -> Game.Game -> Match -> Gen -> Tuple Int Gen
pauseMs limits { thought } game match gen = Tuple (maybe hurried (\ms -> min hurried (ms / limits.pauseShare)) time) next
  where
  time = left game match
  -- 0 から 200 までの数から 100 を引き、-100% から 100% までのばらつきにする。sway も百分率なので、100 で2度割る
  Tuple roll next = below 201 gen
  swayed = Int.toNumber thought.think * (1.0 + Int.toNumber (thought.sway * (roll - 100)) / 10000.0)
  whole = inMs <$> game.setup.settings.timeLimitSeconds
  pressed = case game.state.timeLeftMs, whole of
    Just rest, Just full -> rest * limits.hurryShare < full
    _, _ -> false
  hurried = Int.round (if pressed then swayed * portion (100 - thought.hurry) else swayed)

-- | 百分率を比に直す。
portion :: Int -> Number
portion percent = Int.toNumber percent / 100.0

-- --------------------------------------------------------------- 1. 見渡す

-- | 調べ始めるマス。なぞる操作と「隣と入替え」では駒、置く操作では空きマス。
spotsOf :: Setup -> State -> Array Pos
spotsOf setup state = case setup.settings.control of
  Config.Place -> gaps state.board
  _ -> map _.pos (placed state.board)

-- | 1つのマスからできる手を、すべて調べる。単語ができない手は、実際に打たずに見分ける。
survey :: Mind -> State -> Pos -> Array Candidate
survey { thought, setup } state = case setup.settings.control of
  Config.Trace -> \spot -> tracks setup state spot <#> \{ word, path } ->
    { move: Trace path, gain: worth setup word, words: [ word ], cells: path, growth: 0, value: 0.0 }
  Config.Swap ->
    let
      swapping = exchanges setup state
    in
      \spot -> swapping spot <#> \{ a, b, made } ->
        { move: Swap a b, gain: sum (map (worth setup) made), words: made, cells: [ a, b ], growth: 0, value: 0.0 }
  Config.Place | freeLetters setup.settings -> \spot ->
    if state.supply.remaining == Limited 0 then []
    else let try = put spot in Array.mapMaybe (\{ letter } -> try letter (Write letter spot)) setup.tiles.tiles
  -- 同じ文字の駒は、どれを置いても同じ
  Config.Place -> \spot ->
    let try = put spot in Array.nubByEq (\a b -> a.letter == b.letter) state.hand # Array.mapMaybe \{ id, letter } -> try letter (Place id spot)
  where
  -- マスだけを渡した所で周りを読む。いくつもの文字を試すときは、そこまで渡したもの(try)を使い回す
  put spot = \letter move ->
    if Array.any (isNew setup state) (formed letter) then
      played setup state move <#> \after ->
        { move
        , gain: after.score - state.score
        , words: map _.word (Array.drop (Array.length state.made) after.made)
        , cells: [ spot ]
        , growth: 0
        , value: 0.0
        }
    else Just { move, gain: 0, words: [], cells: [ spot ], growth: grown letter, value: 0.0 }
    where
    formed = spelled setup.dictionary (reading setup) (letterAt state.board) spot
    grown = if thought.build == 0 then const 0 else growing setup.dictionary (reading setup).steps state.board spot

-- | 1つのマスとの、単語ができる入れ替えと、連鎖が止まるまでにできる単語。
-- | 状態までを渡すと盤面を写すので、同じ状態では、そこまで渡したものを使い回す。
exchanges :: Setup -> State -> Pos -> Array { a :: Pos, b :: Pos, made :: Array String }
exchanges setup state = \a -> Array.filter (not <<< Array.null <<< _.made) (beside a <#> \b -> { a, b, made: made a b })
  where
  made = foretell setup state

-- | 手を打った後の状態。打てない手なら Nothing。
played :: Setup -> State -> Move -> Maybe State
played setup state move = case Game.play move { setup, state } of
  Left _ -> Nothing
  Right events -> Just (Game.final events { setup, state }).state

-- | そのマスから始まる、得点になるつなぎ方。
tracks :: Setup -> State -> Pos -> Array Found
tracks setup state = searchFrom (lengths setup) setup.dictionary (isNew setup state) state.board

-- | 単語の得点。
worth :: Setup -> String -> Int
worth { rules } word = points rules.score (letterCount word)

-- ------------------------------------------------------- 2. 見落としと好み

-- | 気づいた手だけを残し、好みの順に breadth 手までに絞る。
notice :: Thinking -> Thinking
notice now = now { gen = rolled.gen, found = kept, stage = Weighing (Array.take thought.breadth ranked) Nothing [] }
  where
  { thought } = now.mind
  rolled = rolls 100 now.gen now.found
  seen = Array.mapMaybe (\{ roll, item } -> if roll < missing item then Nothing else Just item) rolled.items

  -- 長い単語ほど見落としやすい。plainLength 文字までは miss のまま
  missing { words } = case maximum (map letterCount words) of
    Nothing -> 0
    Just length -> thought.miss + thought.longMiss * max 0 (length - now.limits.plainLength)

  -- 単語をすべて見落としたら、最も目立つ(点の低い、短い)1つには気づく
  kept
    | Array.null seen = Array.fromFoldable (minimumBy (comparing _.gain) now.found)
    | otherwise = seen
  ranked = Array.sortWith (Down <<< _.value) (kept <#> \one -> one { value = taste now one })

-- | 打った手だけを見た値打ち。得点を基準に、好みの分を足し引きする。
taste :: Thinking -> Candidate -> Number
taste { mind: { thought, setup, rarity }, view } { gain, words, cells, growth } =
  Int.toNumber gain * portion thought.points * (if view.score < view.rival then 1.0 + portion thought.chase else 1.0)
    + Int.toNumber (thought.length * longer)
    + Int.toNumber (thought.combo * max 0 (Array.length words - 1))
    + (if thought.rare == 0 then 0.0 else Int.toNumber thought.rare * sum (words >>= letters <#> \letter -> fromMaybe 0.0 (Object.lookup letter rarity)))
    + Int.toNumber thought.low * (middle.row - mean _.row)
    - Int.toNumber thought.center * (Number.abs (mean _.column - middle.column) + Number.abs (mean _.row - middle.row))
    + Int.toNumber (thought.build * growth)
  where
  { size } = view.state.board
  longer = maybe 0 (\length -> max 0 (length - (lengths setup).min)) (maximum (map letterCount words))
  middle = { column: Int.toNumber (size.columns - 1) / 2.0, row: Int.toNumber (size.rows - 1) / 2.0 }
  mean part = Int.toNumber (sum (map part cells)) / Int.toNumber (max 1 (Array.length cells))

-- --------------------------------------------------------------- 3. 先を読む

-- | 打った後の depth 手について、それぞれが最も点の高い手を打つとして、ほかの人の点を引き、自分の点を足す。
-- | 読む必要がなければ、手をそのまま Right で返す。
look :: Thinking -> Candidate -> Either Reading Candidate
look now@{ mind: { thought, setup }, view } candidate = onward now { candidate, ply: 0, plies, state: view.state, spots: [], best: Nothing, consider: const [] }
  (\_ -> fromMaybe view.state (played setup view.state candidate.move))
  where
  -- この手で目標の点に届けば、先はない
  ended = maybe false (\goal -> view.score + candidate.gain >= goal) view.match.versus.goal
  plies = if ended then 0 else thought.depth + if view.closing then thought.endDepth else 0

-- | 次の手を読み始める。読む深さまで来ていれば終わる。after は、読み終えた手の後の状態。
onward :: Thinking -> Reading -> (Unit -> State) -> Either Reading Candidate
onward now@{ mind: { setup }, view, limits } reading after
  | reading.ply >= reading.plies = Right reading.candidate
  | otherwise =
      Left reading
        { ply = reading.ply + 1
        , state = state
        -- 盤面が広いときは、打った所に近いマスだけを調べる
        , spots = nearest limits.replySpots view.there setup state reading.candidate.cells
        , best = Nothing
        , consider = considering now (reading.ply + 1) state
        }
      where
      state = after unit

-- | 1マスを調べる。すべて調べたら、最も点の高い手の点を値打ちに加え、次の手へ進む。
foresee :: Thinking -> Reading -> Either Reading Candidate
foresee now@{ mind: { thought }, view } reading@{ candidate, state } = case Array.uncons reading.spots of
  Just { head, tail } -> Left reading { spots = tail, best = best (Array.fromFoldable reading.best <> reading.consider head) }
  Nothing -> case reading.best of
    Nothing -> onward now reading (const state)
    Just { gain, after } -> onward now
      reading { candidate = candidate { value = if mine then candidate.value + gain * portion thought.plan else candidate.value - gain * wary } }
      after
  where
  mover = moverAt view reading.ply
  mine = mover == view.me

  -- 番の回ってくる人の点を、どれだけ気にするか
  wary = portion thought.guard
    * (if view.score > view.rival then 1.0 + portion thought.protect else 1.0)
    * (if (_.score <$> view.match.players !! mover) == Just view.rival then 1.0 + portion thought.leader else 1.0)

  best = maximumBy (comparing _.gain) <<< Array.filter (\one -> one.gain > 0.0)

-- | ply 手先に、番の回ってくる人。
moverAt :: View -> Int -> Int
moverAt view ply = (view.me + ply) `mod` Array.length view.match.players

-- | ply 手先の人が、1つのマスからできる手を調べる関数。
considering :: Thinking -> Int -> State -> Pos -> Array Reply
considering { mind: { setup }, view } ply state =
  if setup.settings.control == Config.Place && not (freeLetters setup.settings) && moverAt view ply /= view.me then hidden
  else replies setup state
  where
  -- ほかの人の手持ちは見えないので、どの文字も持っているかもしれないとし、持っている見込みを掛ける
  hidden spot = placings setup state spot \try -> view.chances # Array.mapMaybe \{ letter, chance } ->
    let
      id = state.supply.nextId
    in
      try letter (Place id spot) (state { hand = [ { id, letter } ] })
        <#> \{ gain, after } -> { gain: gain * chance, after: \_ -> (after unit) { hand = state.hand } }

-- | ほかの人が、それぞれの文字を手持ちに1つ以上持っている見込み。
chancesOf :: Setup -> State -> Array { letter :: String, chance :: Number }
chancesOf { tiles: { tiles } } { hand } = Array.filter (\{ weight } -> weight /= 0) tiles <#> \{ letter, weight } -> { letter, chance: holding weight }
  where
  total = Int.toNumber (max 1 (sum (map _.weight tiles)))
  holding weight = 1.0 - Number.pow (1.0 - Int.toNumber weight / total) (Int.toNumber (Array.length hand))

-- | 1つのマスからできる、点になる手。
replies :: Setup -> State -> Pos -> Array Reply
replies setup state = case setup.settings.control of
  Config.Trace -> \spot -> tracks setup state spot <#> \{ word, path } ->
    { gain: Int.toNumber (worth setup word), after: \_ -> fromMaybe state (played setup state (Trace path)) }
  Config.Swap ->
    let
      swapping = exchanges setup state
    in
      \spot -> swapping spot <#> \{ a, b, made } ->
        { gain: Int.toNumber (sum (map (worth setup) made)), after: \_ -> fromMaybe state (played setup state (Swap a b)) }
  Config.Place | freeLetters setup.settings -> \spot -> placings setup state spot \try ->
    if state.supply.remaining == Limited 0 then []
    else setup.tiles.tiles # Array.mapMaybe \{ letter } -> try letter (Write letter spot) state
  Config.Place -> \spot -> placings setup state spot \try ->
    Array.nubByEq (\a b -> a.letter == b.letter) state.hand # Array.mapMaybe \{ id, letter } -> try letter (Place id spot) state

-- | 実際に打って、点を確かめる。
tried :: Setup -> State -> Move -> Maybe Reply
tried setup state move = played setup state move <#> \after -> { gain: Int.toNumber (after.score - state.score), after: const after }

-- | そのマスに置く手を、each に渡す関数で1つずつ調べる。単語ができない文字なら Nothing。
-- | 1語だけなら、打たなくても点が決まる。2語以上のときは、同じ向きに重なるものを除くので、打って確かめる。
-- | 周りを読むのは、マスごとに1度だけ。
placings :: Setup -> State -> Pos -> ((String -> Move -> State -> Maybe Reply) -> Array Reply) -> Array Reply
placings setup state spot each = each \letter move from -> case Array.filter (isNew setup state) (formed letter) of
  [] -> Nothing
  [ word ] -> Just { gain: Int.toNumber (worth setup word), after: \_ -> fromMaybe from (played setup from move) }
  _ -> tried setup from move
  where
  formed = spelled setup.dictionary (reading setup) (letterAt state.board) spot

-- | 調べ始めるマスのうち、cells に近いものから limit 個。同じ近さなら spotsOf の順。
-- | 広い盤面をすべて並べ替えないよう、十分な数が見つかるまで、調べる範囲を少しずつ広げる。
nearest :: Int -> (Pos -> Boolean) -> Setup -> State -> Array Pos -> Array Pos
nearest limit there setup { board } cells = widen 2
  where
  -- reach は、cells から何マス外側まで調べるか。始めの数と広げ方を変えても、速さが変わるだけで結果は同じ
  widen reach =
    let
      area =
        { left: max 0 (lowest _.column - reach)
        , right: min (board.size.columns - 1) (highest _.column + reach)
        , bottom: max 0 (lowest _.row - reach)
        , top: min (board.size.rows - 1) (highest _.row + reach)
        }
      all = area == whole board.size
      -- 範囲の角には reach より遠いマスもある。その外にもっと近いマスがあるかもしれないので、使わない
      spots = Array.filter (\{ far } -> all || far <= reach) (within area <#> \pos -> { pos, far: distance pos })
    in
      if all || Array.length spots >= limit then map _.pos (Array.take limit (Array.sortWith _.far spots))
      else widen (reach * 2)

  within area = case setup.settings.control of
    Config.Place -> Array.filter (\pos -> isNothing (tileAt board pos) && there pos) (crossings area)
    _ -> Array.filter (isJust <<< tileAt board) (crossings area)

  lowest part = fromMaybe 0 (minimum (map part cells))
  highest part = fromMaybe 0 (maximum (map part cells))
  -- 斜めも1マスと数えた、最も近い cells までの距離
  distance pos = fromMaybe 0 (minimum (map (\cell -> max (abs (cell.column - pos.column)) (abs (cell.row - pos.row))) cells))

-- ------------------------------------------------------------------ 4. 決める

-- | 値打ちの最も高い手を選ぶ。ただし、うっかりすると気づいた手から無作為に、
-- | 手加減するときは最も点の低い手を選ぶ。
decide :: Thinking -> Array Candidate -> Tuple (Maybe Move) Gen
decide { mind: { thought }, view, found, gen } weighed =
  if roll < thought.slip then Tuple (_.move <$> found !! pick) picked
  else if thought.mercy > 0 && view.score - view.rival >= thought.mercy then Tuple (_.move <$> minimumBy (comparing _.gain) found) picked
  else Tuple (_.move <<< snd <$> maximumBy (comparing fst) shaken.scored) shaken.gen
  where
  Tuple roll rolled = below 100 gen
  Tuple pick picked = below (Array.length found) rolled
  shaken = foldl shake { gen: picked, scored: [] } weighed
  shake { gen: before, scored } one =
    let
      Tuple swing next = below (thought.whim * 2 + 1) before
    in
      { gen: next, scored: Array.snoc scored (Tuple (one.value + Int.toNumber (swing - thought.whim)) one) }
