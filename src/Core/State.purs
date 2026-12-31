-- | プレイの状態と、どの操作でも同じ処理(始め方、単語の判定、得点、消した後の落下と補充)。
-- | 操作ごとの違いは Core.Mode の下にある。
module Core.State
  ( Cleared
  , Event(..)
  , Filling
  , Hint
  , Rejection(..)
  , Setup
  , State
  , WordMade
  , award
  , collapse
  , deal
  , dealUntil
  , fresh
  , isNew
  , judge
  , lined
  , lengths
  , makes
  , newWords
  , points
  , preferEasy
  , reading
  , spent
  , without
  ) where

import Prelude

import Core.Board (Board, Letters, Mark, Pos, Supply, Tile, empty, refill, remove, settle, tileAt)
import Core.Config (Amount(..), Rules, Score, Settings, Tiles, boardShape, inMs, minWordLength)
import Core.Dictionary (Dictionary, contains, letterCount)
import Core.Words (Line, PathProblem, Range, Reading, everywhere, spelled, steps, together)
import Data.Array as Array
import Data.Either (Either(..), hush)
import Data.Foldable (foldl)
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Foreign.Object as Object

-- | プレイの間は変わらないもの。easy は、ヒントで先に選ぶやさしい語。
type Setup =
  { rules :: Rules
  , settings :: Settings
  , tiles :: Tiles
  , dictionary :: Dictionary
  , easy :: Set String
  }

-- | 作った単語と、その得点。
type WordMade = { word :: String, points :: Int }

-- | 一度に作った分。1手で何語もできることがある。ids は単語になった駒の番号で、残す設定でなければ消える。
type Cleared = { made :: Array WordMade, ids :: Array Int }

-- | ヒントで示すもの。
-- |
-- | - cells: 光らせるマス
-- | - tile: 光らせる手持ちの駒の番号
-- | - letter: 好きな文字を置くときに勧める文字
type Hint = { cells :: Array Pos, tile :: Maybe Int, letter :: Maybe String }

-- | プレイの途中の状態。このまま JSON にして端末に保存し、次に開いたときの続きに使う。
-- | 項目の名前や型を変えると、保存してある途中のプレイは読めなくなる。
type State =
  { board :: Board
  , supply :: Supply
  -- | 手持ちの駒。置く操作だけが使い、ほかの操作では空
  , hand :: Array Tile
  -- | 残り時間。制限時間がなければ Nothing
  , timeLeftMs :: Maybe Int
  , hintsLeft :: Amount
  , score :: Int
  -- | 作った順に並べた単語
  , made :: Array WordMade
  -- | 残す設定で、これまでに単語になった駒の番号。画面で見分けられるようにする。消す設定では空
  , joined :: Set Int
  -- | 仕掛けのマス(ずらす、回す)。置く操作で、その設定のときだけある。始めに決めて、最後まで変わらない
  , marks :: Array Mark
  }

-- | 手を受け付けない理由。画面に出す文は UI.Text が決める。
data Rejection
  = InvalidPath PathProblem
  | NotInDictionary String
  | AlreadyUsed String
  -- | 入れ替えようとした2つが、上下左右の隣ではない
  | NotNeighbours
  -- | 入れ替えても単語ができない
  | NoWord
  -- | そのマスには置けない、または知らない駒
  | CannotPlace

derive instance Eq Rejection

instance Show Rejection where
  show = case _ of
    InvalidPath problem -> "(InvalidPath " <> show problem <> ")"
    NotInDictionary word -> "(NotInDictionary " <> show word <> ")"
    AlreadyUsed word -> "(AlreadyUsed " <> show word <> ")"
    NotNeighbours -> "NotNeighbours"
    NoWord -> "NoWord"
    CannotPlace -> "CannotPlace"

-- | 空いたマスを補充で埋める方法。
type Filling = Board -> Supply -> { board :: Board, supply :: Supply }

-- | 1手で起きたこと。画面はこの順に見せる。
data Event
  -- | 入れ替えた、または置いた直後の状態
  = Moved State
  -- | 単語ができた
  | Cleared Cleared
  -- | 消えた後、落下や補充まで済んだ状態
  | Settled State

-- | 得点0、作った単語なしの状態。
fresh :: Setup -> Board -> Supply -> State
fresh { settings } board supply =
  { board
  , supply
  , hand: []
  , timeLeftMs: inMs <$> settings.timeLimitSeconds
  , hintsLeft: settings.hints
  , score: 0
  , made: []
  , joined: Set.empty
  , marks: []
  }

-- | 欠けていないマスをすべて駒で埋めた、始まりの状態。
-- | 最初に並べる駒は、補充の数に含めない。
deal :: Setup -> Supply -> State
deal setup supply = fresh setup filled.board (filled.supply { remaining = supply.remaining })
  where
  blank = empty (boardShape setup.rules setup.settings)
  filled = refill setup.tiles.tiles blank (supply { remaining = Unlimited })

-- | 条件に合う始まりの状態ができるまで、作り直す。
-- | 文字や盤面の設定によっては見つからないので、dealAttempts 回で止め、最後のものを使う。
dealUntil :: Setup -> (State -> Boolean) -> (Supply -> State) -> Supply -> State
dealUntil setup accept build = attempt setup.rules.dealAttempts
  where
  attempt :: Int -> Supply -> State
  attempt tries supply =
    let
      state = build supply
    in
      -- 進んだ乱数を引き継ぐので、次は違う盤面になる
      if tries <= 1 || accept state then state else attempt (tries - 1) state.supply

-- | 単語とみなす長さの範囲。
lengths :: Setup -> Range
lengths { rules, settings } = { min: minWordLength rules settings, max: rules.maxWordLength }

-- | 「隣と入替え」と置く操作での、一直線の並びの読み方。
reading :: Setup -> Reading
reading setup = { range: lengths setup, steps: steps setup.settings.directions }

-- | 得点は、文字数の exponent 乗に coefficient を掛けたもの。
points :: Score -> Int -> Int
points score length = Int.pow length score.exponent * score.coefficient

-- | 辞書にあり、まだ使っていない単語か。
judge :: Setup -> State -> String -> Either Rejection WordMade
judge setup state word
  | not (contains setup.dictionary word) = Left (NotInDictionary word)
  | not (isNew setup state word) = Left (AlreadyUsed word)
  | otherwise = Right { word, points: points setup.rules.score (letterCount word) }

-- | 今作れば得点になる単語か。辞書は調べ直さないので、word には辞書にある語だけを渡す。
-- | Core.Words の探索は辞書にある語しか返さないので、その結果にそのまま使える。
isNew :: Setup -> State -> String -> Boolean
isNew setup state word = setup.rules.allowRepeatedWords || not (Array.any (\made -> made.word == word) state.made)

-- | もう得点にならない単語。同じ単語を何度も使える設定では、いつも空。
spent :: Setup -> State -> Array String
spent setup state = if setup.rules.allowRepeatedWords then [] else map _.word state.made

-- | isNew のうち、やさしい語。ヒントで先に選ぶ。
isEasy :: Setup -> State -> String -> Boolean
isEasy setup state word = Set.member word setup.easy && isNew setup state word

-- | ヒントに使うものを1つ選ぶ。search は、渡した条件に合う単語ができる手を1つ探す関数。
-- | やさしい語ができる手を先に探す。探すのに時間がかかるので、見つかれば2度目は調べない。
preferEasy :: forall a. Setup -> State -> ((String -> Boolean) -> Maybe a) -> Maybe a
preferEasy setup state search = case search (isEasy setup state) of
  Nothing -> search (isNew setup state)
  found -> found

-- | 盤面のどこかに、今作れば得点になる単語が一直線に並んでいるか。
lined :: Setup -> State -> Boolean
lined setup state = Array.any (isNew setup state <<< _.word) (everywhere setup.dictionary (reading setup) state.board)

-- | そのマスに letter を置くと、そこを通る並びに accept が認める単語ができるか。
-- | accept には、辞書にある語だけを渡す。
makes :: (String -> Boolean) -> Setup -> Letters -> Pos -> String -> Boolean
makes accept setup letters pos = Array.any accept <<< spelled setup.dictionary (reading setup) letters pos

-- | 並びのうち、今作れば得点になり、一度に成り立つ単語と、そのマス。長いものから並べる。1つもなければ Nothing。
newWords :: Setup -> State -> Array Line -> Maybe { cleared :: Cleared, cells :: Array Pos }
newWords setup state lines = case together (Array.filter fresh' lines) of
  [] -> Nothing
  chosen ->
    let
      cells = Array.nub (chosen >>= _.path)
    in
      Just
        { cleared:
            { made: Array.mapMaybe (hush <<< judge setup state <<< _.word) chosen
            , ids: Array.mapMaybe (map _.id <<< tileAt state.board) cells
            }
        , cells
        }
  where
  -- isNew と同じだが、連鎖では並びも使用済みの単語も多いので、先に表にしてから調べる
  used = Object.fromFoldable (map (\word -> Tuple word unit) (spent setup state))
  fresh' line = not (Object.member line.word used)

-- | 単語を記録に加え、得点を足す。盤面は変えない。駒を残す設定では、単語になった駒を覚えておく。
award :: Setup -> Cleared -> State -> State
award { settings } { made, ids } state = state
  { score = foldl (\sum one -> sum + one.points) state.score made
  , made = state.made <> made
  , joined = if settings.keep then foldl (flip Set.insert) state.joined ids else state.joined
  }

-- | 単語になった駒を消した盤面。駒を残す設定では、そのまま返す。
without :: Setup -> Array Pos -> Board -> Board
without { settings } cells board = if settings.keep then board else remove cells board

-- | 単語の駒を消し、上の駒を落とし、空いた所を fill で補充する。なぞる操作と「隣と入替え」で使う。
-- | 駒を残す設定では、盤面は変えない。
collapse :: Filling -> Setup -> Cleared -> Array Pos -> State -> State
collapse fill setup cleared cells state
  | setup.settings.keep = award setup cleared state
  | otherwise = award setup cleared state { board = filled.board, supply = filled.supply }
      where
      filled = fill (settle (Array.nub (map _.column cells)) (remove cells state.board)) state.supply
