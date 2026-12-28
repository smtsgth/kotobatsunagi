-- | 対戦の進み方。1つの盤面を、2人以上が1手ずつ交代で使う。
-- |
-- | 盤面、補充、使った単語は全員で共有し、Core.State の State をそのまま使う。手持ちの駒、残り時間、
-- | ヒントの残りは人ごとに持ち、番が来た人の分を State に入れて遊ぶ。こうすると、1手の決まり
-- | (Core.Game)は1人のときと同じものを使える。
module Core.Match
  ( Finish(..)
  , Match
  , Player
  , Turn(..)
  , advance
  , current
  , left
  , pass
  , rank
  , start
  , tick
  , turnOver
  , winners
  ) where

import Prelude

import Core.Board (Tile)
import Core.Config (Amount(..), inMs)
import Core.Game (Game)
import Core.Game as Game
import Core.Mode.Place (dealHand)
import Core.Random (Gen, below, fromSeed)
import Core.State (Setup, WordMade)
import Core.Versus (Thought, Versus, VersusInfo, playing, thoughtOf)
import Data.Array ((!!))
import Data.Array as Array
import Data.Foldable (foldl, maximum)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Ord.Down (Down(..))
import Data.Tuple (Tuple(..))

-- | 参加者。hand、timeLeftMs、hintsLeft は、自分の番の間は State のほうが新しい。
type Player =
  { name :: String
  -- | CPU の考え方。人なら Nothing
  , cpu :: Maybe Thought
  -- | CPU がどの単語を知っているかを決める種
  , seed :: Int
  , score :: Int
  , made :: Array WordMade
  , hand :: Array Tile
  , timeLeftMs :: Maybe Int
  , hintsLeft :: Amount
  -- | 終えた番の数。CPU の疲れに使う
  , turns :: Int
  }

-- | 対戦の途中の状態。State と一緒に保存し、続きに使う。
type Match =
  { players :: Array Player
  -- | 番の人の、players の中の位置
  , turn :: Int
  -- | 続けて手を打たなかった(パスか時間切れの)数。全員が続けて打たなかったら終わる
  , passes :: Int
  -- | この1手の残り時間
  , turnLeftMs :: Maybe Int
  -- | CPU の気まぐれに使う乱数。盤面の補充の乱数とは分ける
  , gen :: Gen
  -- | 始めたときの設定。「もう一度」と、1手の時間、目標の点に使う
  , versus :: Versus
  }

-- | 対戦が終わった理由。
data Finish
  -- | 誰も手を打てない
  = Stuck
  | AllPassed
  -- | パスなしの対戦で、全員が続けて1手の時間を使い切った
  | AllLate
  | GoalReached
  -- | 全員が持ち時間を使い切った
  | OutOfTime

derive instance Eq Finish

instance Show Finish where
  show = case _ of
    Stuck -> "Stuck"
    AllPassed -> "AllPassed"
    AllLate -> "AllLate"
    GoalReached -> "GoalReached"
    OutOfTime -> "OutOfTime"

-- | 番が終わった後。Finished でも、得点は最後の1手まで入っている。
data Turn
  = Next { game :: Game, match :: Match }
  | Finished Finish { game :: Game, match :: Match }

-- | 種から始める。盤面は1人で始めるときと同じになる。
start :: VersusInfo -> Versus -> Setup -> Int -> { game :: Game, match :: Match }
start info versus setup seed =
  { game: game { state { supply = dealt.supply } }
  , match:
      { players: dealt.players
      , turn: 0
      , passes: 0
      , turnLeftMs: turnTime versus
      , gen
      , versus
      }
  }
  where
  game = Game.start setup seed
  { state } = game
  Tuple seats gen = (if versus.shuffled then shuffle else Tuple) (playing versus) (fromSeed (seed + 1))

  -- 最初の人は、盤面と一緒に配られた手持ちを使う。手持ちのある遊び方なら、後の人にも補充を減らさずに配る
  dealt = foldl deal { players: [], supply: state.supply } seats
  deal { players, supply } seat =
    let
      index = Array.length players
      Tuple tiles rest = if Array.null state.hand then Tuple [] supply else dealHand setup (supply { remaining = Unlimited })
      first = index == 0
    in
      { players: Array.snoc players
          { name: seat.name
          , cpu: thoughtOf info seat
          , seed: seed + index
          , score: 0
          , made: []
          , hand: if first then state.hand else tiles
          , timeLeftMs: state.timeLeftMs
          , hintsLeft: state.hintsLeft
          , turns: 0
          }
      , supply: if first then supply else rest { remaining = supply.remaining }
      }

-- | 1手にかけられる時間。
turnTime :: Versus -> Maybe Int
turnTime versus = inMs <$> versus.turnSeconds

-- | 席の順をくじで決める。
-- | Core.Random の shuffled とは乱数の使い方が違い、替えると、同じ種でも始める順が変わる。
shuffle :: forall a. Array a -> Gen -> Tuple (Array a) Gen
shuffle items gen
  | Array.null items = Tuple [] gen
  | otherwise =
      let
        Tuple index next = below (Array.length items) gen
        Tuple others last = shuffle (fromMaybe [] (Array.deleteAt index items)) next
      in
        Tuple (maybe others (Array.cons <@> others) (items !! index)) last

-- | 番の人。
current :: Match -> Maybe Player
current match = match.players !! match.turn

-- | 手を打った後に呼ぶ。得点を番の人に付け、打てる次の人に回す。
advance :: { game :: Game, match :: Match } -> Turn
advance { game, match } = handOver { game, match: match { passes = 0 } }

-- | 手を打たずに、次の人に回す。時間切れもこれで扱う。
-- | パスなしの対戦では、時間切れのときだけ呼ぶ。手のない人は handOver が飛ばすので、呼ばなくても止まらない。
-- | 持ち時間が尽きて抜けた人がいれば、残った人がもう一度打てるよう、パスを数え直す。
pass :: { game :: Game, match :: Match } -> Turn
pass { game, match } = handOver { game, match: match { passes = if Game.timeUp game then 0 else match.passes + 1 } }

-- | 得点を付け、終わりか、次の人の番かを決める。
handOver :: { game :: Game, match :: Match } -> Turn
handOver { game, match } = case reached, remaining, find 1 of
  true, _, _ -> Finished GoalReached here
  _, [], _ -> Finished OutOfTime here
  _, _, _ | match.passes >= Array.length remaining -> Finished (if match.versus.passing then AllPassed else AllLate) here
  _, _, Nothing -> Finished Stuck here
  _, _, Just next -> Next next
  where
  players = fromMaybe match.players (Array.modifyAt match.turn (settle game match) match.players)
  settled = match { players = players }
  here = { game, match: settled }
  count = Array.length players
  remaining = Array.filter hasTime players
  hasTime player = player.timeLeftMs /= Just 0
  reached = maybe false (\goal -> Array.any (\player -> player.score >= goal) players) match.versus.goal

  -- 持ち時間があり、打てる手もある人を、隣から順に探す。一回りして自分に戻ることもある
  find step
    | step > count = Nothing
    | otherwise =
        let
          turn = (match.turn + step) `mod` count
          seated = sit game <$> Array.find hasTime (Array.fromFoldable (players !! turn))
        in
          case seated of
            Just ready | Game.movesLeft ready > 0 ->
              Just { game: ready, match: settled { turn = turn, turnLeftMs = turnTime match.versus } }
            _ -> find (step + 1)

-- | 番の人の持ち物を State に入れる。
sit :: Game -> Player -> Game
sit game player = game { state { hand = player.hand, timeLeftMs = player.timeLeftMs, hintsLeft = player.hintsLeft } }

-- | State から、番の人の持ち物と、この番に作った単語を受け取る。
-- | State の得点と単語は全員の合計なので、これまでの合計との差が、この番の分になる。
settle :: Game -> Match -> Player -> Player
settle { state } match player = player
  { score = player.score + state.score - total _.score
  , made = player.made <> Array.drop (total (_.made >>> Array.length)) state.made
  , hand = state.hand
  , timeLeftMs = state.timeLeftMs
  , hintsLeft = state.hintsLeft
  , turns = player.turns + 1
  }
  where
  total count = foldl (\sum one -> sum + count one) 0 match.players

-- | この1手の時間を減らす。持ち時間は Core.Game の tick が減らす。
tick :: Int -> Match -> Match
tick elapsedMs match = match { turnLeftMs = map (\ms -> max 0 (ms - elapsedMs)) match.turnLeftMs }

-- | この1手の時間を使い切ったか。
turnOver :: Match -> Boolean
turnOver match = match.turnLeftMs == Just 0

-- | 番の人がこの1手に使える残り時間。1手の時間と持ち時間の短いほう。
left :: Game -> Match -> Maybe Int
left { state } match = case match.turnLeftMs, state.timeLeftMs of
  Just a, Just b -> Just (min a b)
  Just a, Nothing -> Just a
  Nothing, b -> b

-- | 得点の高い順に、順位を付けて並べる。同じ得点なら同じ順位。
rank :: Match -> Array { place :: Int, player :: Player }
rank { players } = Array.sortWith (Down <<< _.score) players <#> \player ->
  { place: 1 + Array.length (Array.filter (\other -> other.score > player.score) players), player }

-- | 最も得点の高い人。同点なら2人以上になる。
winners :: Match -> Array Player
winners { players } = Array.filter (\player -> Just player.score == maximum (map _.score players)) players
