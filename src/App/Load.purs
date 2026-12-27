-- | 始めに1度だけ、設定ファイル、単語の一覧、絵柄を読み込む。
-- | 誤りの文は、text.json を読めないときにも出すので、ここに直接書いてある。
module App.Load
  ( Design
  , Loaded
  , Paint
  , designName
  , load
  ) where

import Prelude

import Affjax.ResponseFormat as ResponseFormat
import Affjax.StatusCode (StatusCode(..))
import Affjax.Web as Affjax
import Control.Monad.Except (ExceptT(..), runExceptT, withExceptT)
import Core.Config (Config, parseConfig, readSources)
import Core.Config as Config
import Core.Dictionary (Dictionary)
import Core.Dictionary as Dictionary
import Data.Array as Array
import Data.Bifunctor (lmap)
import Data.Either (Either(..))
import Data.Maybe (maybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String (Pattern(..), split)
import Data.Traversable (traverse)
import Data.TraversableWithIndex (traverseWithIndex)
import Effect.Aff (Aff)
import JSURI (encodeURIComponent)

-- | 遊ぶのに必要な、すべてのデータ。easy はヒントで先に選ぶやさしい語。
type Loaded =
  { config :: Config
  , dictionary :: Dictionary
  , easy :: Set String
  , backgrounds :: Array Paint
  , surfaces :: Array Paint
  , designs :: Array Design
  }

-- | 背景か盤面の柄。css は、色と絵柄を入れた CSS の変数。
type Paint = { id :: String, name :: String, css :: String }

-- | 駒の柄。どの柄も選択肢や取り混ぜで同時に使うので、柄ごとに番号付きの変数にする。
-- | css は変数を決める指定、face はその変数を使って駒の面を塗る指定。
type Design = { id :: String, name :: String, css :: String, face :: String }

-- | 失敗したら、画面に出す文を返す。足りない値を黙って補うことはしない。
load :: Aff (Either (Array String) Loaded)
load = runExceptT do
  sources <- readSources fetch
  config <- except (lmap (map Config.describeError) (parseConfig sources))
  let path = config.dictionary.wordList
  source <- fetch path
  dictionary <- except (lmap (\e -> [ path <> " の " <> Dictionary.describeError e ]) (Dictionary.parse config.tiles source))
  easy <- Set.fromFoldable <<< Array.filter (_ /= "") <<< split (Pattern "\n") <$> fetch config.dictionary.easyWordList
  painted <- traverse paint config.backgrounds
  covered <- traverse cover config.surfaces
  designed <- traverseWithIndex draw config.designs
  pure { config, dictionary, easy, backgrounds: painted, surfaces: covered, designs: designed }
  where
  -- CSS の変数にして渡し、style.css で使う
  paint { id, name, color, panel, ink, button, image } = do
    picture <- maybe (pure "none") embed image
    pure { id, name, css: "--background:" <> color <> ";--panel:" <> panel <> ";--ink:" <> ink <> ";--button-ink:" <> button <> ";--picture:" <> picture }

  cover { id, name, color, line, rim, image } = do
    picture <- embed image
    pure { id, name, css: "--board:" <> color <> ";--board-line:" <> line <> ";--board-rim:" <> rim <> ";--board-picture:" <> picture }

  draw index { id, name, color, image } = do
    picture <- embed image
    pure { id, name, css: "--" <> designName index <> ":" <> picture <> " center / 100% 100% " <> color, face: "var(--" <> designName index <> ")" }

  -- 選んだ後は通信なしで使えるよう、絵柄は中身ごと埋め込む
  embed path = do
    drawing <- fetch path
    pure (maybe "none" (\source -> "url(\"data:image/svg+xml," <> source <> "\")") (encodeURIComponent drawing))

  except :: forall a. Either (Array String) a -> ExceptT (Array String) Aff a
  except = ExceptT <<< pure

-- | public/ から見た場所のファイルを読む。
fetch :: String -> ExceptT (Array String) Aff String
fetch path = withExceptT Array.singleton $ ExceptT $ Affjax.get ResponseFormat.string path <#> case _ of
  Left _ -> Left (path <> " を読み込めません")
  Right { status: StatusCode status, body }
    | status == 200 -> Right body
    | otherwise -> Left (path <> " を読み込めません(状態 " <> show status <> ")")

-- | 柄の番号から決まる、CSS の変数の名前。
designName :: Int -> String
designName index = "design-" <> show index
