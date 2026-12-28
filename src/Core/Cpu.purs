-- | CPU の考え方。Core.Versus の Thought の値に従って、1手を選ぶ。
-- |
-- | 考える順は次のとおり。どの段も、画面を止めないよう少しずつ(step ごとに)進められる。
-- |
-- | 1. 見渡す(survey): マスを無作為な順に調べ、知っている単語ができる手を集める
-- | 2. 見落とす(notice): 気づかなかった手を除き、好みで点を付け、上位だけを残す
-- | 3. 先を読む(foresee): その手の後に、ほかの人と自分が取れる点を見積もる
-- | 4. 決める(decide): 気まぐれ、うっかり、手加減を加えて選ぶ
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

import Core.Board (Board, Pos, Tile, placed, tileAt, vacant, gaps)
import Core.Config (Amount(..), TileWeight, freeLetters, letters)
import Core.Config as Config
import Core.Dictionary (Dictionary, hasPrefix, only)
import Core.Game (Move(..))
import Core.Game as Game
import Core.Match (Match, Player, current, left)
import Core.Random (Gen, below, fromSeed)
import Core.State (Setup, State, isNew, lengths, makes, reading)
import Core.Versus (Limits, Thought)
import Core.Words (Step, pathsFrom)
import Data.Array ((!!))
import Data.Array as Array
import Data.Either (Either(..), either)
import Data.Foldable (foldl, maximum, maximumBy, minimumBy, sum)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Number as Number
import Data.Ord (abs)
import Data.Ord.Down (Down(..))
import Data.Set as Set
import Data.String (joinWith)
import Data.String.CodePoints as String
import Data.Tuple (Tuple(..), fst, snd)
import Foreign.Object (Object)
import Foreign.Object as Object

-- | CPU の頭の中。1回の対戦の間は変わらない。
type Mind =
  { thought :: Thought
  -- | dictionary を、この CPU の知っている単語だけにしたもの
  , setup :: Setup
  -- | 文字ごとの珍しさ。0 が最もよく出る文字、1 に近いほど珍しい
  , rarity :: Object Number
  }

-- | 知っている単語を決める。同じ種なら、いつも同じ単語を知っている。
mindOf :: Setup -> Int -> Thought -> Mind
mindOf setup seed thought =
  { thought, setup: setup { dictionary = only known setup.dictionary }, rarity: rarityOf setup.tiles.tiles }
  where
  -- 約10万語を調べるので、くじの結果だけで決まる語では、長さや、やさしい語かどうかを調べない
  known index word =
    if roll >= most then false
    else if not (fits (String.length word)) then false
    else roll < least || roll < (if Set.member word setup.easy then thought.easyWords else thought.vocabulary)
    where
    roll = if sure then 0 else fst (below 100 (fromSeed (seed + index)))
  least = min thought.easyWords thought.vocabulary
  most = max thought.easyWords thought.vocabulary
  fits count = count >= thought.shortest && count <= thought.longest
  -- すべての単語を知っているなら、くじは要らない
  sure = least >= 100

rarityOf :: Array TileWeight -> Object Number
rarityOf tiles = Object.fromFoldable (tiles <#> \{ letter, weight } -> Tuple letter (1.0 - Int.toNumber weight / most))
  where
  most = Int.toNumber (max 1 (fromMaybe 1 (maximum (map _.weight tiles))))

-- | 打てる手。after は打った後の状態で、補充の駒はまだ入っていない。
type Candidate =
  { move :: Move
  , after :: State
  , gain :: Int
  -- | この手で作る単語
  , words :: Array String
  -- | 触れるマス
  , cells :: Array Pos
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
  , found :: Array Candidate
  , stage :: Stage
  }

data Stage
  = Surveying
  -- | これから先を読む手と、読み終えた手
  | Weighing (Array Candidate) (Array Candidate)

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
  }

-- ------------------------------------------------------------- 考える順

-- | 番の人として考え始める。
begin :: Limits -> Mind -> State -> Match -> Thinking
begin limits mind state match =
  { mind, view, limits, gen, spots, quota, found: [], stage: Surveying }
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
    }
  Tuple spots gen = shuffled (spotsOf mind.setup state) match.gen
  -- 疲れるほど、見渡す広さが減る。全く見なくなることはない
  sight = max 1 (mind.thought.sight - mind.thought.fatigue * view.turns)
  quota = clamp 1 limits.surveySpots (Int.ceil (Int.toNumber (Array.length spots * sight) / 100.0))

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
      { spots = tail, quota = now.quota - 1, found = now.found <> survey false now.mind now.view.state head }
    _ -> Left (notice now)
  Weighing waiting ready -> case Array.uncons waiting of
    Just { head, tail } -> Left now { stage = Weighing tail (Array.snoc ready (foresee now head)) }
    Nothing -> Right (decide now ready)

-- | 計算の時間が尽きたとき。残りを調べずに、ここまでで決める。
hasten :: Thinking -> Tuple (Maybe Move) Gen
hasten now = case now.stage of
  Surveying -> finish (notice now)
  Weighing _ _ -> finish now
  where
  finish thinking = case thinking.stage of
    -- 先を読んだ手と読んでいない手は比べられないので、読み終えた手があれば、その中から選ぶ
    Weighing waiting ready -> decide thinking (if Array.null ready then waiting else ready)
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
  Tuple roll next = below 201 gen
  swayed = Int.toNumber thought.think * (1.0 + Int.toNumber (thought.sway * (roll - 100)) / 10000.0)
  whole = (_ * 1000) <$> game.setup.settings.timeLimitSeconds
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

-- | 1つのマスからできる手を、すべて試す。scoring なら、置くだけで単語ができない手を先に除く。
-- | 置く手は数が多いので、点になる手だけが要る先読みでは、除いておくとずっと速い。
survey :: Boolean -> Mind -> State -> Pos -> Array Candidate
survey scoring { setup } state spot = Array.mapMaybe attempt moves
  where
  free = freeLetters setup.settings

  useful :: forall r. { letter :: String | r } -> Boolean
  useful { letter } = not scoring || makes (isNew setup state) setup state.board spot letter
  moves = case setup.settings.control of
    Config.Trace -> (\path -> { move: Trace path, cells: path }) <$> pathsFrom (lengths setup) setup.dictionary (isNew setup state) state.board spot
    Config.Swap -> [ spot { column = spot.column + 1 }, spot { row = spot.row + 1 } ] <#> \other ->
      { move: Swap spot other, cells: [ spot, other ] }
    Config.Place | free -> if state.supply.remaining == Limited 0 then [] else Array.filter useful setup.tiles.tiles <#> \{ letter } -> { move: Write letter spot, cells: [ spot ] }
    -- 同じ文字の駒は、どれを置いても同じ
    Config.Place -> Array.filter useful (Array.nubByEq (\a b -> a.letter == b.letter) state.hand) <#> \{ id } -> { move: Place id spot, cells: [ spot ] }

  attempt { move, cells } = case Game.play move { setup, state } of
    Left _ -> Nothing
    Right events ->
      let
        after = (Game.final events { setup, state }).state
        words = map _.word (Array.drop (Array.length state.made) after.made)
      in
        Just { move, after, gain: after.score - state.score, words, cells, value: 0.0 }

-- ------------------------------------------------------- 2. 見落としと好み

-- | 気づいた手だけを残し、好みの順に breadth 手までに絞る。
notice :: Thinking -> Thinking
notice now = now { gen = seen.gen, found = kept, stage = Weighing (Array.take thought.breadth ranked) [] }
  where
  { thought } = now.mind
  seen = foldl look { gen: now.gen, kept: [] } now.found
  look { gen, kept: before } candidate =
    let
      Tuple roll next = below 100 gen
    in
      { gen: next, kept: if roll < missing candidate then before else Array.snoc before candidate }

  -- 長い単語ほど見落としやすい。plainLength 文字までは miss のまま
  missing { words } = case maximum (map String.length words) of
    Nothing -> 0
    Just length -> thought.miss + thought.longMiss * max 0 (length - now.limits.plainLength)

  -- 単語をすべて見落としたら、最も目立つ(点の低い、短い)1つには気づく
  kept
    | Array.null seen.kept = Array.fromFoldable (minimumBy (comparing _.gain) now.found)
    | otherwise = seen.kept
  ranked = Array.sortWith (Down <<< _.value) (kept <#> \one -> one { value = taste now one })

-- | 打った手だけを見た値打ち。得点を基準に、好みの分を足し引きする。
taste :: Thinking -> Candidate -> Number
taste { mind: { thought, setup, rarity }, view } { gain, words, cells, after } =
  Int.toNumber gain * portion thought.points * (if view.score < view.rival then 1.0 + portion thought.chase else 1.0)
    + Int.toNumber (thought.length * longer)
    + Int.toNumber (thought.combo * max 0 (Array.length words - 1))
    + Int.toNumber thought.rare * sum (words >>= letters <#> \letter -> fromMaybe 0.0 (Object.lookup letter rarity))
    + Int.toNumber thought.low * (middle.row - mean _.row)
    - Int.toNumber thought.center * (Number.abs (mean _.column - middle.column) + Number.abs (mean _.row - middle.row))
    + (if Array.null words then Int.toNumber (thought.build * sum (map (growing (reading setup).steps setup.dictionary after.board) cells)) else 0.0)
  where
  { size } = view.state.board
  longer = maybe 0 (\length -> max 0 (length - (lengths setup).min)) (maximum (map String.length words))
  middle = { column: Int.toNumber (size.columns - 1) / 2.0, row: Int.toNumber (size.rows - 1) / 2.0 }
  mean part = Int.toNumber (sum (map part cells)) / Int.toNumber (max 1 (Array.length cells))

-- | 置いた駒を含む並びが単語の始まりになっていて、続きを置けるなら、その長さ。読む向きごとの合計。
growing :: Array Step -> Dictionary -> Board -> Pos -> Int
growing ways dictionary board pos = sum (map run ways)
  where
  run way =
    if Array.length line.tiles >= 2 && vacant board line.next && hasPrefix dictionary (joinWith "" (map _.letter line.tiles)) then Array.length line.tiles
    else 0
    where
    forward cell = { column: cell.column + way.column, row: cell.row + way.row }
    back cell = { column: cell.column - way.column, row: cell.row - way.row }
    first = rewind pos
    rewind cell = if isJust (tileAt board (back cell)) then rewind (back cell) else cell
    line = follow first []

    follow :: Pos -> Array Tile -> { tiles :: Array Tile, next :: Pos }
    follow cell before = case tileAt board cell of
      Nothing -> { tiles: before, next: cell }
      Just tile -> follow (forward cell) (Array.snoc before tile)

-- --------------------------------------------------------------- 3. 先を読む

-- | 打った後の depth 手について、それぞれが最も点の高い手を打つとして、ほかの人の点を引き、自分の点を足す。
foresee :: Thinking -> Candidate -> Candidate
foresee { mind, view, limits } candidate = candidate { value = go 1 candidate.after candidate.value }
  where
  { thought, setup } = mind
  count = Array.length view.match.players
  -- この手で目標の点に届けば、先はない
  ended = maybe false (\goal -> view.score + candidate.gain >= goal) view.match.versus.goal
  plies = if ended then 0 else thought.depth + if view.closing then thought.endDepth else 0

  go ply state value
    | ply > plies = value
    | otherwise =
        let
          mover = (view.me + ply) `mod` count
          mine = mover == view.me
        in
          case reply mine state of
            Nothing -> go (ply + 1) state value
            Just { gain, after } -> go (ply + 1) after
              (if mine then value + gain * portion thought.plan else value - gain * wary mover)

  -- 番の回ってくる人の点を、どれだけ気にするか
  wary mover = portion thought.guard
    * (if view.score > view.rival then 1.0 + portion thought.protect else 1.0)
    * (if (_.score <$> view.match.players !! mover) == Just view.rival then 1.0 + portion thought.leader else 1.0)

  -- その人の最も点の高い手。盤面が広いときは、打った所に近いマスだけを調べる
  reply mine state = best (Array.take limits.replySpots (Array.sortWith near (spotsOf setup state)) >>= consider)
    where
    hidden = setup.settings.control == Config.Place && not (freeLetters setup.settings) && not mine
    consider spot
      -- ほかの人の手持ちは見えないので、どの文字も持っているかもしれないとし、持っている見込みを掛ける
      | hidden = setup.tiles.tiles >>= \{ letter, weight } ->
          if weight == 0 then []
          else survey true mind (state { hand = [ { id: state.supply.nextId, letter } ] }) spot <#> \{ gain, after } ->
            { gain: Int.toNumber gain * holding weight, after: after { hand = state.hand } }
      | otherwise = survey true mind state spot <#> \{ gain, after } -> { gain: Int.toNumber gain, after }

  near pos = fromMaybe 0 (Array.head (Array.sort (map (\cell -> max (abs (cell.column - pos.column)) (abs (cell.row - pos.row))) candidate.cells)))
  best = maximumBy (comparing _.gain) <<< Array.filter (\one -> one.gain > 0.0)

  total = Int.toNumber (max 1 (sum (map _.weight setup.tiles.tiles)))
  holding weight = 1.0 - Number.pow (1.0 - Int.toNumber weight / total) (Int.toNumber (Array.length view.state.hand))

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

-- | 並びを無作為に入れ替える。広い盤面でも速いよう、乱数を付けて並べ替える。
shuffled :: forall a. Array a -> Gen -> Tuple (Array a) Gen
shuffled items gen = Tuple (map snd (Array.sortWith fst marked.items)) marked.gen
  where
  marked = foldl mark { gen, items: [] } items
  mark { gen: before, items: ready } item =
    let
      Tuple key next = below top before
    in
      { gen: next, items: Array.snoc ready (Tuple key item) }
