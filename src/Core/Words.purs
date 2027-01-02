-- | 盤面から単語を読み取る関数をまとめたもの。操作ごとに読み方が違う。
-- |
-- | - なぞる操作は、指が通った「経路」を検査し(validate)、作れる単語をすべて探す(makeable、paths)。
-- | - 「隣と入替え」と置く操作は、「一直線の並び」を、設定で選んだ向きに読む(everywhere、through、together)。
-- |
-- | 辞書にあるかどうかの最終判断は Core.State の judge が受け持ち、ここでは文字の並びだけを扱う。
module Core.Words
  ( Chained
  , Chaining
  , Found
  , Line
  , Path
  , PathProblem(..)
  , Range
  , Reading
  , Step
  , chained
  , changed
  , changedIn
  , everywhere
  , firstPath
  , growing
  , landed
  , makeable
  , paths
  , renewed
  , searchFrom
  , spelled
  , steps
  , through
  , together
  , validate
  ) where

import Prelude

import Core.Board (Board, Letters, Pos, Tile, adjacent, letterAt, placed, tileAt, vacant)
import Core.Config (BoardShape, BoardSize, Directions(..))
import Core.Dictionary (Dictionary, Tree, tree)
import Data.Array ((!!))
import Data.Array as Array
import Data.Either (Either(..), note)
import Data.Foldable (and, foldl)
import Data.Function.Uncurried (Fn2, Fn3, Fn4, Fn5, runFn2, runFn3, runFn4, runFn5)
import Data.Maybe (Maybe(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Traversable (traverse)
import Unsafe.Reference (unsafeRefEq)

-- | つないだマス。先に通ったものから並べる。
type Path = Array Pos

-- | 単語とみなす長さの範囲。両端を含む。
type Range = { min :: Int, max :: Int }

-- ---------------------------------------------------------------- 経路の検査

-- | 経路が単語にならない理由。
data PathProblem
  -- | 盤面の外、欠けたマス、空きマスを通った
  = NoTile
  | SameTileTwice
  | NotAdjacent
  | TooShort
  | TooLong

derive instance Eq PathProblem

instance Show PathProblem where
  show = case _ of
    NoTile -> "NoTile"
    SameTileTwice -> "SameTileTwice"
    NotAdjacent -> "NotAdjacent"
    TooShort -> "TooShort"
    TooLong -> "TooLong"

-- | 有効な経路なら、通った駒を順に返す。
-- | 理由が2つ以上あるときは、上に書いたものを優先する。長さは、つなぎ方が正しいときだけ問題にする。
validate :: Range -> Board -> Path -> Either PathProblem (Array Tile)
validate length board path = do
  tiles <- note NoTile (traverse (tileAt board) path)
  when (Array.length (Array.nub path) /= Array.length path) (Left SameTileTwice)
  -- 経路と、1つずらした経路を組にすると、続けて通った2マスの組になる
  unless (and (Array.zipWith adjacent path (Array.drop 1 path))) (Left NotAdjacent)
  when (Array.length path < length.min) (Left TooShort)
  when (Array.length path > length.max) (Left TooLong)
  pure tiles

-- ------------------------------------------------------- つないで作れる単語の探索

-- | 見つけた単語と、そのつなぎ方。
type Found = { word :: String, path :: Path }

-- | accept が認める単語を、重複なしで集める。同じ単語を何通りにつなげても1つと数える。
-- | limit 語を超えたら、残りの駒は調べない。大きな盤面をすべて調べると、1手ごとに何秒もかかる。
makeable :: Int -> Range -> Dictionary -> (String -> Boolean) -> Board -> Set String
makeable limit range dictionary accept board = go 0 Set.empty
  where
  starts = placed board
  go index found = case starts !! index of
    Just { pos } | Set.size found <= limit ->
      go (index + 1) (foldl (flip (Set.insert <<< _.word)) found (searchFrom range dictionary accept board pos))
    _ -> found

-- | accept が認める単語になる、すべてのつなぎ方。
paths :: Range -> Dictionary -> (String -> Boolean) -> Board -> Array Path
paths range dictionary accept board =
  placed board >>= \{ pos } -> map _.path (searchFrom range dictionary accept board pos)

-- | paths の最初の1つ。見つかった所で探すのをやめる。
firstPath :: Range -> Dictionary -> (String -> Boolean) -> Board -> Maybe Path
firstPath range dictionary accept board =
  Array.findMap (\{ pos } -> _.path <$> Array.head (searchFrom range dictionary accept board pos)) (placed board)

-- | 1つの駒から始めて、隣の駒へ1つずつ伸ばす深さ優先探索。
-- |
-- | 総当たりでは組み合わせが多すぎるので、「今の文字で始まる語」が辞書になくなった所で打ち切る。
-- | accept には、辞書にある語だけを渡す。
searchFrom :: Range -> Dictionary -> (String -> Boolean) -> Board -> Pos -> Array Found
searchFrom range dictionary accept board = runFn5 searchImpl (tree dictionary) range accept (letterAt board)

-- | searchFrom の計算。前から順に、木、長さの範囲、accept、盤面、始めるマス。
foreign import searchImpl :: Fn5 Tree Range (String -> Boolean) Letters Pos (Array Found)

-- ------------------------------------------------------------- 一直線の並び

-- | 1文字進むごとに動く、列と段の数。段は下から数えるので、下へ読むなら row は -1。
type Step = { column :: Int, row :: Int }

-- | 一直線の並びの読み方。
type Reading = { range :: Range, steps :: Array Step }

-- | 読む向き。同じ長さの単語が並んだときは、先に書いた向きのものを先に数える。
steps :: Directions -> Array Step
steps = case _ of
  Straight -> straight
  Diagonal -> forward
  AllWays -> forward <> map (\{ column, row } -> { column: -column, row: -row }) forward
  where
  -- 左から右、上から下
  straight = [ { column: 1, row: 0 }, { column: 0, row: -1 } ]
  -- 斜めは、どちらも左から右へ読む。右下へ、右上へ
  forward = straight <> [ { column: 1, row: -1 }, { column: 1, row: 1 } ]

-- | 一直線に、途切れず並んだ文字。path は step の向きに読んだ順。
type Line = { word :: String, path :: Array Pos, step :: Step }

-- | 盤面全体の、辞書にある単語の並び。向きは steps の順、同じ向きの中では下の段(縦なら左の列)から並べる。
-- | 「さくら」が並んでいれば、「さく」や「くら」も、辞書にあれば含む。
everywhere :: Dictionary -> Reading -> Board -> Array Line
everywhere dictionary reading board = linesIn dictionary reading board (map _.pos (placed board))

-- | before から駒が変わったマスを含む並び。並べる順は everywhere と同じ。
-- | 大きな盤面で、1手ごとに全体を読み直さずに済ませる。
changed :: Dictionary -> Board -> Reading -> Board -> Array Line
changed dictionary before reading board = linesIn dictionary reading board (differing before board)

-- | last での changed の結果 lines を、駒がさらに動いた board での結果に直す。順は everywhere と違うことがある。
-- | 連鎖のたびに読み直すのは、last から変わったマスを通る並びだけで済む。
renewed :: Dictionary -> Board -> Reading -> Board -> Board -> Array Line -> Array Line
renewed dictionary before reading last board lines =
  Array.filter (not <<< Array.any (differs last board) <<< _.path) lines
    <> Array.filter (Array.any (differs before board) <<< _.path) (linesIn dictionary reading board (differing last board))

-- | changed と同じだが、駒が変わったかもしれない範囲 area が分かっているときに、その外を調べずに済ませる。
changedIn :: Array Pos -> Dictionary -> Board -> Reading -> Board -> Array Line
changedIn area dictionary before reading board = linesIn dictionary reading board (Array.filter (differs before board) area)

-- | そのマスの駒が、2つの盤面で違うか。
differs :: Board -> Board -> Pos -> Boolean
differs a b pos = case tileAt a pos, tileAt b pos of
  Just old, Just new -> old.id /= new.id
  Nothing, Nothing -> false
  _, _ -> true

-- | 駒が違うすべてのマス。
-- | 1手で変わる列は少なく、変わらない列は同じ配列のまま残るので、中を見ずに飛ばす。
differing :: Board -> Board -> Array Pos
differing a b = Array.concat (Array.mapWithIndex inColumn (Array.zipWith unsafeRefEq a.columns b.columns))
  where
  inColumn column same = if same then [] else Array.filter (differs a b) (Array.range 0 (b.size.rows - 1) <#> { column, row: _ })

-- | そのマスを含む並び。
through :: Dictionary -> Reading -> Board -> Pos -> Array Line
through dictionary reading board pos = linesIn dictionary reading board [ pos ]

-- | cells のどれかを含む、辞書にある単語の並び。
linesIn :: Dictionary -> Reading -> Board -> Array Pos -> Array Line
linesIn dictionary reading board = runFn5 linesImpl (tree dictionary) reading board.size (letterAt board)

-- | linesIn の計算。前から順に、木、読み方、盤面の大きさ、盤面、通るマス。
foreign import linesImpl :: Fn5 Tree Reading BoardSize Letters (Array Pos) (Array Line)

-- | そのマスに letter を置いたときに、そのマスを通って並ぶ、辞書にある単語。今そのマスにある駒は見ない。
-- | 場所は返さない代わりに through よりずっと速い。周りを読むのは letter を渡す前の1度だけなので、
-- | 同じマスでいくつもの文字を試すときは、letter の手前まで渡したものを使い回す。
spelled :: Dictionary -> Reading -> Letters -> Pos -> String -> Array String
spelled dictionary = runFn4 spelledImpl (tree dictionary)

-- | spelled の計算。マスまで渡すと周りを読み、文字を受け取る関数を返す。
foreign import spelledImpl :: Fn4 Tree Reading Letters Pos (String -> Array String)

-- | そのマスに letter を置いたときに、一度に成り立つ単語。そのマスを通る並びに fixed を加え、used を除いて
-- | together で選んだものと同じで、順も同じ。fixed は、letter によらず並んでいて、そのマスを通らない並び。
-- | Core.Mode.Place の foretell だけが使う。used、盤面と fixed、マスの順に、そこまで渡したものを使い回せる。
landed :: Dictionary -> Reading -> Array String -> Letters -> Array Line -> Pos -> String -> Array String
landed dictionary = runFn3 landedImpl (tree dictionary)

-- | landed の計算。3番目は、もう使えない単語。
foreign import landedImpl :: Fn3 Tree Reading (Array String) (Letters -> Array Line -> Pos -> String -> Array String)

-- | そのマスに letter を置くと、並びの全体が単語の始まりになり、続きも置けるなら、その長さ。読む向きごとの合計。
-- | spelled と同じく、letter の手前まで渡したものを使い回せる。
growing :: Dictionary -> Array Step -> Board -> Pos -> String -> Int
growing dictionary ways board = runFn5 growingImpl (tree dictionary) ways (letterAt board) (vacant board)

-- | growing の計算。4番目は、そのマスに駒を置けるかを調べる関数。
foreign import growingImpl :: Fn5 Tree (Array Step) Letters (Pos -> Boolean) Pos (String -> Int)

-- | 並びの中から、一度に成り立つものを選ぶ。長いものから順に、同じ長さなら everywhere の順で先のものから選ぶ。
-- | 渡す並びの順にはよらない。
-- | 同じ単語は1つだけ。同じ向きで駒を共有する単語も、先に選んだほうだけにする
-- | (「さくら」と「さく」なら「さくら」)。向きが違えば、駒を共有していてもすべて選ぶ。
together :: Array Line -> Array Line
together = runFn2 togetherImpl (steps AllWays)

-- | together の計算。始めの引数は、並べる順を決めるための、すべての読む向き。
foreign import togetherImpl :: Fn2 (Array Step) (Array Line) (Array Line)

-- | 「隣と入替え」の連鎖の決まり。used はもう使えない単語、most は連鎖の回数の上限、keep は単語の駒を残すか。
type Chaining = { range :: Range, steps :: Array Step, most :: Int, keep :: Boolean, used :: Array String }

-- | 2つのマスの駒を入れ替えたときに、連鎖が止まるまでに起きること。駒は補充しない。
-- |
-- | - made: できる単語。できる順に並べる
-- | - left: 連鎖が止まった後の、列ごとの駒の並び。下の段から、そこにある駒が始めにいたマスを並べる。
-- |   駒がなくなったマスは盤面の外のマスで表す。何も動かなかった列は空の配列にする
type Chained = { made :: Fn2 Pos Pos (Array String), left :: Fn2 Pos Pos (Array (Array Pos)) }

-- | 入れ替えの連鎖を見積もる下ごしらえ。Core.Mode.Swap だけが使う。
-- | 盤面を写すので、同じ盤面でいくつもの入れ替えを試すときは、返したものを使い回す。
chained :: Dictionary -> Chaining -> Board -> Chained
chained dictionary chaining board = runFn4 chainedImpl (tree dictionary) chaining { size: board.size, missing: board.missing } (letterAt board)

-- | chained の計算。前から順に、木、決まり、盤面の形、盤面。
foreign import chainedImpl :: Fn4 Tree Chaining BoardShape Letters Chained
