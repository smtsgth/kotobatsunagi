-- | 盤面から単語を読み取る関数をまとめたもの。操作ごとに読み方が違う。
-- |
-- | - なぞる操作は、指が通った「経路」を検査し(validate)、作れる単語をすべて探す(makeable、paths)。
-- | - 「隣と入替え」と置く操作は、縦横の「一直線の並び」を読む(everywhere、through、longest)。
-- |
-- | 辞書にあるかどうかの最終判断は Core.State の judge が受け持ち、ここでは文字の並びだけを扱う。
module Core.Words
  ( Line
  , Path
  , PathProblem(..)
  , Range
  , changed
  , everywhere
  , firstPath
  , longest
  , makeable
  , paths
  , pathsFrom
  , spelled
  , through
  , validate
  ) where

import Prelude

import Core.Board (Board, Pos, Tile, adjacent, placed, tileAt)
import Core.Dictionary (Dictionary, hasPrefix)
import Data.Array ((!!))
import Data.Array as Array
import Data.Either (Either(..), note)
import Data.Foldable (and, foldl)
import Data.Maybe (Maybe(..), maybe)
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

-- | 縦か横の一直線に、途切れず並んだ文字。横は左から右、縦は上から下に読む。
type Line = { word :: String, path :: Array Pos }

-- | 盤面全体の並び。横を先に下の段から、次に縦を左の列から並べる。
everywhere :: Range -> Board -> Array Line
everywhere range board = linesIn (const true)
  { rows: Array.range 0 (board.size.rows - 1), columns: Array.range 0 (board.size.columns - 1) }
  (\_ _ -> true)
  range
  board

-- | before から駒が変わったマスを含む並び。並べる順は everywhere と同じ。
-- | 大きな盤面で、1手ごとに全体を読み直さずに済ませる。辞書の語の始まりにならない並びも、先に除く。
changed :: Dictionary -> Board -> Range -> Board -> Array Line
changed dictionary before range board = linesIn (hasPrefix dictionary)
  { rows: Array.filter (\row -> Array.any (Array.elem row) differing) (Array.range 0 (board.size.rows - 1))
  , columns: Array.catMaybes (Array.mapWithIndex (\column rows -> if Array.null rows then Nothing else Just column) differing)
  }
  (\pos tile -> differs (tileAt before pos) (Just tile))
  range
  board
  where
  -- 列ごとの、変わった段
  differing = Array.zipWith
    (\old new -> Array.catMaybes (Array.mapWithIndex (\row differ -> if differ then Just row else Nothing) (Array.zipWith differs old new)))
    before.columns
    board.columns
  differs old new = case old, new of
    Just a, Just b -> a.id /= b.id
    Nothing, Nothing -> false
    _, _ -> true

-- | そのマスを含む並び。
through :: Range -> Board -> Pos -> Array Line
through range board pos = linesIn (const true) { rows: [ pos.row ], columns: [ pos.column ] } (\at _ -> at == pos) range board

-- | 選んだ段と列(どちらも小さい順)の中の、wanted に合う駒を1つでも含む並び。
-- | wanted に合う駒は、選んだ段と列の交わる所だけにあること。
-- | grows が偽になった文字列は、それより長く伸ばさない。
linesIn :: (String -> Boolean) -> { rows :: Array Int, columns :: Array Int } -> (Pos -> Tile -> Boolean) -> Range -> Board -> Array Line
linesIn grows chosen wanted range board = (rows <> columns) >>= windows grows wanted range board
  where
  rows = chosen.rows <#> \row -> near chosen.columns board.size.columns <#> \column -> { column, row }
  -- 段は下から数えるので、上から読むために大きいほうから並べる
  columns = chosen.columns <#> \column -> Array.reverse (near chosen.rows board.size.rows) <#> \row -> { column, row }
  -- 小さい順に並んだ番号から、1語で届く範囲だけを読む
  near indexes count = case Array.head indexes, Array.last indexes of
    Just first, Just last -> Array.range (max 0 (first - range.max + 1)) (min (count - 1) (last + range.max - 1))
    _, _ -> []

-- | 一直線のマスから、長さが範囲に入り、駒が途切れずに続き、wanted に合う部分をすべて取り出す。
-- | 「さくら」が並んでいれば、範囲によっては「さく」や「くら」も含む。
windows :: (String -> Boolean) -> (Pos -> Tile -> Boolean) -> Range -> Board -> Array Pos -> Array Line
windows grows wanted range board line = case Array.findIndex hit tiles, Array.findLastIndex hit tiles of
  -- wanted に合う駒まで届く所からだけ始める
  Just first, Just last -> Array.range (max 0 (first - range.max + 1)) last >>= from
  _, _ -> []
  where
  tiles = line <#> \pos -> tileAt board pos <#> \tile -> { letter: tile.letter, wanted: wanted pos tile }
  hit = maybe false _.wanted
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
          ( if touched && index - start + 1 >= range.min then Array.snoc found { word: longer, path: Array.slice start (index + 1) line }
            else found
          )
    _ -> found

-- | そのマスに letter を置いたときに、そのマスを通って並ぶ文字列。今そのマスにある駒は見ない。
-- | 場所は返さない代わりに through より速い。周りを読むのは letter を渡す前の1度だけなので、
-- | 同じマスでいくつもの文字を試すときは、letter の手前まで渡したものを使い回す。
spelled :: Range -> Board -> Pos -> String -> Array String
spelled range board pos = \letter -> map (\{ before, after } -> before <> letter <> after) around'
  where
  around' = axis (\n -> pos { column = pos.column + n }) <> axis (\n -> pos { row = pos.row - n })
  axis at = do
    before <- ends (\word next -> next <> word) (at <<< negate)
    after <- ends (<>) at
    let length = before.length + 1 + after.length
    if length >= range.min && length <= range.max then [ { before: before.word, after: after.word } ] else []

  -- 隣から外へ、途切れるまでの文字列。何もつなげない場合も含む
  ends join' at = go 1 [ { word: "", length: 0 } ] ""
    where
    go n found word = case tileAt board (at n) of
      Just tile | n < range.max ->
        let
          longer = join' word tile.letter
        in
          go (n + 1) (Array.snoc found { word: longer, length: n }) longer
      _ -> found

-- | 最も長いもの。同じ長さなら先に並んでいるもの。
longest :: Array Line -> Maybe Line
longest = foldl better Nothing
  where
  better best line = case best of
    Just current | Array.length current.path >= Array.length line.path -> best
    _ -> Just line
