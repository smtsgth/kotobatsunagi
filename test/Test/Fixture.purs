-- | テストで使う小さな部品。
module Test.Fixture
  ( at
  , boardOf
  , drawn
  , evenly
  , failLeft
  , setupWith
  , shipped
  , sources
  , tilesOf
  ) where

import Prelude

import Core.Board (Board, exists, tileAt)
import Core.Config (Config, Pos, TileWeight, Tiles)
import Core.Config.Parse (Sources)
import Core.Dictionary (parse)
import Core.State (Setup)
import Data.Array ((!!))
import Data.Array as Array
import Data.Either (Either, either)
import Data.Maybe (Maybe(..), maybe)
import Data.Set as Set
import Data.String (joinWith)
import Data.String.CodePoints as String
import Effect.Aff (Aff)
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Exception (throw)
import Foreign.Object as Object
import Tools.Files (readConfig, readSources)

-- | 同梱している設定ファイルの中身。
sources :: Aff Sources
sources = liftEffect readSources

-- | 同梱している設定。
shipped :: Aff Config
shipped = liftEffect readConfig

-- | 失敗なら、その理由でテストを落とす。
failLeft :: forall m e a. MonadEffect m => Show e => Either e a -> m a
failLeft = either (liftEffect <<< throw <<< show) pure

-- | 単語の一覧だけを差し替えた、始める前の用意。list は文字コード順に書く。
setupWith :: Tiles -> Config -> Array String -> Aff Setup
setupWith tiles config list = do
  dictionary <- failLeft (parse tiles (joinWith "\n" list))
  pure { rules: config.rules, settings: config.rules.defaults, tiles, dictionary, easy: Set.empty }

-- | 左から column 列目、下から row 段目のマス。どちらも 0 から数える。
at :: Int -> Int -> Pos
at column row = { column, row }

-- | どれも同じ出やすさの文字。
evenly :: Array String -> Array TileWeight
evenly = map { letter: _, weight: 1 }

-- | 小さい文字の対応と、文字を選ぶ一覧のない駒の設定。
tilesOf :: Array String -> Tiles
tilesOf letters = { tiles: evenly letters, plain: evenly letters, small: Object.empty, enlarge: Object.empty, keyboard: [] }

-- | 上の段から順に書いた文字で盤面を作る。空きは「.」、欠けは「×」で書く。
boardOf :: Array String -> Board
boardOf lines =
  { size: { columns, rows: Array.length lines }
  , missing: do
      row <- Array.range 0 (Array.length lines - 1)
      column <- Array.range 0 (columns - 1)
      if letterAt column (Array.reverse lines !! row) == Just "×" then [ { column, row } ] else []
  , columns: Array.range 0 (columns - 1) <#> \column ->
      Array.mapWithIndex (tile column) (Array.reverse lines)
  }
  where
  letterAt column line = String.singleton <$> (line >>= \letters -> String.toCodePointArray letters !! column)

  columns = maybe 0 String.length (Array.head lines)

  tile column row line = case letterAt column (Just line) of
    Just letter | letter /= "." && letter /= "×" -> Just { id: row * columns + column, letter }
    _ -> Nothing

-- | boardOf の逆。
drawn :: Board -> Array String
drawn board = Array.range (board.size.rows - 1) 0 <#> \row ->
  joinWith "" (Array.range 0 (board.size.columns - 1) <#> \column -> maybe (if exists board { column, row } then "." else "×") _.letter (tileAt board { column, row }))
