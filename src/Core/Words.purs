-- | 盤面から単語を読み取る関数をまとめたもの。操作ごとに読み方が違う。
-- |
-- | - なぞる操作は、指が通った「経路」を検査し(validate)、作れる単語をすべて探す(makeable、paths)。
-- | - 「隣と入替え」と置く操作は、「一直線の並び」を、設定で選んだ向きに読む(everywhere、through、together)。
-- |
-- | 辞書にあるかどうかの最終判断は Core.State の judge が受け持ち、ここでは文字の並びだけを扱う。
module Core.Words
  ( Line
  , Path
  , PathProblem(..)
  , Range
  , Reading
  , Step
  , changed
  , everywhere
  , firstPath
  , makeable
  , paths
  , pathsFrom
  , spells
  , steps
  , through
  , together
  , validate
  ) where

import Prelude

import Core.Board (Board, Pos, Tile, adjacent, placed, tileAt)
import Core.Config (Directions(..))
import Core.Dictionary (Dictionary, hasPrefix)
import Data.Array ((!!))
import Data.Array as Array
import Data.Array.NonEmpty (NonEmptyArray)
import Data.Array.NonEmpty as NonEmpty
import Data.Either (Either(..), note)
import Data.Foldable (and, foldl)
import Data.Maybe (Maybe(..))
import Data.Ord (abs)
import Data.Ord.Down (Down(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Traversable (traverse)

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

-- | そのマスから始まるつなぎ方だけ。CPU が、盤面を少しずつ調べるのに使う。
pathsFrom :: Range -> Dictionary -> (String -> Boolean) -> Board -> Pos -> Array Path
pathsFrom range dictionary accept board = map _.path <<< searchFrom range dictionary accept board

-- | paths の最初の1つ。見つかった所で探すのをやめる。
firstPath :: Range -> Dictionary -> (String -> Boolean) -> Board -> Maybe Path
firstPath range dictionary accept board =
  Array.findMap (\{ pos } -> _.path <$> Array.head (searchFrom range dictionary accept board pos)) (placed board)

-- | 1つの駒から始めて、隣の駒へ1つずつ伸ばす深さ優先探索。
-- |
-- | 総当たりでは組み合わせが多すぎるので、「今の文字で始まる語」が辞書になくなった所で打ち切る。
-- | 辞書は並べ替え済みで、この確認は二分探索で済む。
searchFrom :: Range -> Dictionary -> (String -> Boolean) -> Board -> Pos -> Array Found
searchFrom range dictionary accept board = extend [] ""
  where
  -- before はここまでの経路、prefix はその文字。pos を足して調べ、さらに隣へ伸ばす
  extend :: Path -> String -> Pos -> Array Found
  extend before prefix pos = case tileAt board pos of
    Nothing -> []
    Just tile ->
      let
        word = prefix <> tile.letter
      in
        if Array.elem pos before || not (hasPrefix dictionary word) then []
        else
          let
            path = Array.snoc before pos
            length = Array.length path
            here = if length >= range.min && accept word then [ { word, path } ] else []
          in
            if length >= range.max then here else here <> (around pos >>= extend path word)

-- | 周りの8マス。盤面の外も含むので、使う側が tileAt で確かめる。
around :: Pos -> Array Pos
around pos = do
  column <- [ pos.column - 1, pos.column, pos.column + 1 ]
  row <- [ pos.row - 1, pos.row, pos.row + 1 ]
  if column == pos.column && row == pos.row then [] else [ { column, row } ]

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

-- | 盤面全体の並び。grows が偽になった文字列は、それより長く伸ばさない。
everywhere :: (String -> Boolean) -> Reading -> Board -> Array Line
everywhere grows reading board = linesIn grows reading board (map _.pos (placed board))

-- | before から駒が変わったマスを含む並び。
-- | 大きな盤面で、1手ごとに全体を読み直さずに済ませる。辞書の語の始まりにならない並びも、先に除く。
changed :: Dictionary -> Board -> Reading -> Board -> Array Line
changed dictionary before reading board = linesIn (hasPrefix dictionary) reading board differing
  where
  differing = join (Array.mapWithIndex inColumn (Array.zipWith (Array.zipWith differs) before.columns board.columns))
  inColumn column rows = Array.catMaybes (Array.mapWithIndex (\row differ -> if differ then Just { column, row } else Nothing) rows)
  differs old new = case old, new of
    Just a, Just b -> a.id /= b.id
    Nothing, Nothing -> false
    _, _ -> true

-- | そのマスを含む並び。
through :: Reading -> Board -> Pos -> Array Line
through reading board pos = linesIn (const true) reading board [ pos ]

-- | wanted のマスを1つでも含む並び。向きは steps の順、同じ向きの中では下の段(縦なら左の列)から並べる。
linesIn :: (String -> Boolean) -> Reading -> Board -> Array Pos -> Array Line
linesIn grows { range, steps: ways } board wanted = ways >>= \step ->
  let
    -- 同じ直線に乗るマスは track が同じで、読む順に along が大きくなる
    track pos = pos.row * step.column - pos.column * step.row
    along pos = pos.column * step.column + pos.row * step.row
  in
    Array.groupAllBy (comparing track) (Array.sortWith along wanted) >>= windows grows range board step

-- | 1本の直線から、長さが範囲に入り、駒が途切れずに続き、wanted のマスを含む部分をすべて取り出す。
-- | wanted は、その直線に乗るマスを読む順に並べたもの。
-- | 「さくら」が並んでいれば、範囲によっては「さく」や「くら」も含む。
windows :: (String -> Boolean) -> Range -> Board -> Step -> NonEmptyArray Pos -> Array Line
windows grows range board step wanted = Array.range 0 (last + reach) >>= from
  where
  first = NonEmpty.head wanted
  reach = range.max - 1
  -- 最初の wanted のマスから、pos まで何マス進むか
  distance pos = max (abs (pos.column - first.column)) (abs (pos.row - first.row))
  hits = map (\pos -> distance pos + reach) (NonEmpty.toArray wanted)
  last = distance (NonEmpty.last wanted)

  -- wanted のマスまで届く範囲だけを読む。盤面の外は空きと同じに扱う
  line = Array.range (-reach) (last + reach) <#> \n -> { column: first.column + step.column * n, row: first.row + step.row * n }
  tiles = Array.mapWithIndex (\index pos -> tileAt board pos <#> \tile -> { letter: tile.letter, wanted: Array.elem index hits }) line
  from start = extend start start "" false []

  -- 始まりを決め、途切れるか最長になるまで1文字ずつ伸ばす
  extend :: Int -> Int -> String -> Boolean -> Array Line -> Array Line
  extend start index word before found = case join (tiles !! index) of
    Just tile | index - start < range.max ->
      let
        longer = word <> tile.letter
        touched = before || tile.wanted
      in
        if not (grows longer) then found
        else extend start (index + 1) longer touched
          ( if touched && index - start + 1 >= range.min then Array.snoc found { word: longer, path: Array.slice start (index + 1) line, step }
            else found
          )
    _ -> found

-- | そのマスに letter を置くと、そこを通る並びに accept が認める単語ができるか。今そのマスにある駒は見ない。
-- | 場所は返さない代わりに through より速い。周りを読むのは letter を渡す前の1度だけなので、
-- | 同じマスでいくつもの文字を試すときは、letter の手前まで渡したものを使い回す。
-- | grows が偽になった文字列は、それより長く伸ばさない。
spells :: (String -> Boolean) -> (String -> Boolean) -> Reading -> Board -> Pos -> String -> Boolean
spells grows accept { range, steps: ways } board pos = \letter -> Array.any (along letter) around'
  where
  around' = ways <#> \step ->
    let
      reach sign = letters \n -> { column: pos.column + sign * step.column * n, row: pos.row + sign * step.row * n }
    in
      { before: beginnings (reach (-1)), after: reach 1 }

  -- 隣から外へ、途切れるまでの文字
  letters at = go 1 []
    where
    go n found = case tileAt board (at n) of
      Just tile | n < range.max -> go (n + 1) (Array.snoc found tile.letter)
      _ -> found
  -- 単語の始まりから、このマスの手前までの文字列。このマスから始まる場合も含む
  beginnings = Array.cons { word: "", length: 0 }
    <<< Array.scanl (\start letter -> { word: letter <> start.word, length: start.length + 1 }) { word: "", length: 0 }

  along letter { before, after } = Array.any (\start -> extend after 0 (start.word <> letter) (start.length + 1)) before

  extend :: Array String -> Int -> String -> Int -> Boolean
  extend after index word length
    | length > range.max || not (grows word) = false
    | length >= range.min && accept word = true
    | otherwise = case after !! index of
        Just letter -> extend after (index + 1) (word <> letter) (length + 1)
        Nothing -> false

-- | 並びの中から、一度に成り立つものを選ぶ。長いものから順に、同じ長さなら先に並んでいるものから選ぶ。
-- | 同じ単語は1つだけ。同じ向きで駒を共有する単語も、先に選んだほうだけにする
-- | (「さくら」と「さく」なら「さくら」)。向きが違えば、駒を共有していてもすべて選ぶ。
together :: Array Line -> Array Line
together = foldl add [] <<< Array.sortWith (Down <<< Array.length <<< _.path)
  where
  add chosen line = if Array.any (clashes line) chosen then chosen else Array.snoc chosen line
  clashes a b = a.word == b.word || (a.step == b.step && Array.any (Array.elem <@> b.path) a.path)
