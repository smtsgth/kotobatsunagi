-- | 始めに1度だけ、設定ファイル、単語の一覧、絵柄を読み込む。大きい意味の一覧だけは、画面を出した後に読む。
-- | 誤りの文は、text.json を読めないときにも出すので、ビルドで中に入れてある(Core.Bundled)。
module App.Load
  ( Design
  , Loaded
  , Paint
  , designFace
  , load
  , loadMeanings
  , variables
  ) where

import Prelude

import Affjax.ResponseFormat as ResponseFormat
import Affjax.StatusCode (StatusCode(..))
import Affjax.Web as Affjax
import Control.Monad.Except (ExceptT(..), runExceptT, withExceptT)
import Core.Bundled (fill, messages)
import Core.Config (Config)
import Core.Config.Parse (describeError, parseConfig, readSources)
import Core.Dictionary (Dictionary)
import Core.Dictionary as Dictionary
import Core.Meanings (Glossary(..))
import Core.Meanings as Meanings
import Data.Array as Array
import Data.Bifunctor (lmap)
import Data.Either (Either(..), either)
import Data.Maybe (maybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String (joinWith)
import Data.Traversable (traverse)
import Data.TraversableWithIndex (traverseWithIndex)
import Data.Tuple (Tuple(..))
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
  config <- except (lmap (map describeError) (parseConfig sources))
  let path = config.dictionary.wordList
  source <- fetch path
  dictionary <- except (lmap (\e -> [ fill messages.inDictionary [ Tuple "path" path, Tuple "problem" (Dictionary.describeError e) ] ]) (Dictionary.parse config.tiles source))
  easy <- Set.fromFoldable <<< Dictionary.lines <$> fetch config.dictionary.easyWordList
  painted <- traverse paint config.backgrounds
  covered <- traverse cover config.surfaces
  designed <- traverseWithIndex draw config.designs
  pure { config, dictionary, easy, backgrounds: painted, surfaces: covered, designs: designed }
  where
  -- CSS の変数にして渡し、style.css で使う
  paint { id, name, color, panel, ink, button, image } = do
    picture <- maybe (pure "none") embed image
    pure { id, name, css: variables [ Tuple "background" color, Tuple "panel" panel, Tuple "ink" ink, Tuple "button-ink" button, Tuple "picture" picture ] }

  cover { id, name, color, line, rim, image } = do
    picture <- embed image
    pure { id, name, css: variables [ Tuple "board" color, Tuple "board-line" line, Tuple "board-rim" rim, Tuple "board-picture" picture ] }

  draw index { id, name, color, image } = do
    picture <- embed image
    pure { id, name, css: variables [ Tuple (designName index) (picture <> " center / 100% 100% " <> color) ], face: designFace index }

  -- 選んだ後は通信なしで使えるよう、絵柄は中身ごと埋め込む
  embed path = do
    drawing <- fetch path
    pure (maybe "none" (\source -> "url(\"data:image/svg+xml," <> source <> "\")") (encodeURIComponent drawing))

  except :: forall a. Either (Array String) a -> ExceptT (Array String) Aff a
  except = ExceptT <<< pure

-- | 作った単語の意味を読む。なくても遊べるので、失敗しても誤りにはしない。
loadMeanings :: Config -> Aff Glossary
loadMeanings config = either (const Unavailable) (Ready <<< Meanings.parse) <$> runExceptT (fetch config.dictionary.meaningList)

-- | public/ から見た場所のファイルを読む。
fetch :: String -> ExceptT (Array String) Aff String
fetch path = withExceptT Array.singleton $ ExceptT $ Affjax.get ResponseFormat.string path <#> case _ of
  Left _ -> Left (fill messages.unreadable [ Tuple "path" path ])
  Right { status: StatusCode status, body }
    | status == 200 -> Right body
    | otherwise -> Left (fill messages.badStatus [ Tuple "path" path, Tuple "status" (show status) ])

-- | CSS の変数を決める指定。
variables :: Array (Tuple String String) -> String
variables = joinWith ";" <<< map \(Tuple name value) -> "--" <> name <> ":" <> value

-- 柄の番号から決まる、CSS の変数の名前
designName :: Int -> String
designName index = "design-" <> show index

-- | その番号の柄で、駒の面を塗る指定。
designFace :: Int -> String
designFace index = "var(--" <> designName index <> ")"
