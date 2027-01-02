-- | ファイルの読み込み。題名画面を早く出すため、始めは設定ファイルだけを読み(load)、
-- | 単語の一覧、絵柄、意味の一覧は、画面を出した後に読む。
-- | 誤りの文は、text.json を読めないときにも出すので、ビルドで中に入れてある(Core.Bundled)。
module App.Load
  ( Design
  , Loaded
  , Paint
  , Words
  , designFace
  , load
  , loadMeanings
  , loadPictures
  , loadWords
  , variables
  ) where

import Prelude

import Affjax.ResponseFormat as ResponseFormat
import Affjax.StatusCode (StatusCode(..))
import Affjax.Web as Affjax
import Control.Monad.Except (ExceptT(..), runExceptT, withExceptT)
import Control.Parallel (parallel, sequential)
import Core.Bundled (fill, messages)
import Core.Config (Config)
import Core.Config.Parse (describeError, parseConfig, readSources)
import Core.Dictionary (Dictionary)
import Core.Dictionary as Dictionary
import Core.Meanings (Glossary(..))
import Core.Meanings as Meanings
import Core.Ruby as Ruby
import Data.Array as Array
import Data.Bifunctor (lmap)
import Data.Either (Either(..), either)
import Data.FunctorWithIndex (mapWithIndex)
import Data.Maybe (maybe)
import Data.Set (Set)
import Data.Set as Set
import Data.String (joinWith)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff)
import UI.Browser (addressOf, keepPictures, marked)

-- | 題名画面を出すのに必要なデータ。単語の一覧と絵柄は大きいので、画面を出してから読む。
type Loaded =
  { config :: Config
  , backgrounds :: Array Paint
  , surfaces :: Array Paint
  , designs :: Array Design
  }

-- | 遊び始めるのに必要な単語。plain は小さい「っゃゅょ」を使わない語だけの一覧、easy はヒントで先に選ぶやさしい語。
type Words = { dictionary :: Dictionary, plain :: Dictionary, easy :: Set String }

-- | 背景か盤面の柄。css は、色と絵柄を入れた CSS の変数。
type Paint = { id :: String, name :: String, css :: String }

-- | 駒の柄。どの柄も選択肢や取り混ぜで同時に使うので、柄ごとに番号付きの変数にする。
-- | css は変数を決める指定、face はその変数を使って駒の面を塗る指定。
type Design = { id :: String, name :: String, css :: String, face :: String }

-- | 設定ファイルを同時に読む。失敗したら、画面に出す文を返す。足りない値を黙って補うことはしない。
load :: Aff (Either (Array String) Loaded)
load = runExceptT do
  sources <- sequential (readSources (parallel <<< fetch))
  config <- except (lmap (map describeError) (parseConfig sources))
  pure
    { config
    , backgrounds: map paint config.backgrounds
    , surfaces: map cover config.surfaces
    , designs: mapWithIndex draw config.designs
    }
  where
  -- CSS の変数にして渡し、style.css で使う
  paint { id, name, color, panel, ink, button, image } =
    { id
    , name
    , css: variables
        [ Tuple "background" color, Tuple "panel" panel, Tuple "ink" ink, Tuple "button-ink" button, Tuple "picture" (maybe "none" picture image) ]
    }

  cover { id, name, color, line, rim, image } =
    { id, name, css: variables [ Tuple "board" color, Tuple "board-line" line, Tuple "board-rim" rim, Tuple "board-picture" (picture image) ] }

  draw index { id, name, color, image } =
    { id, name, css: variables [ Tuple (designName index) (picture image <> " center / 100% 100% " <> color) ], face: designFace index }

  -- 変数の中の場所は、使う側の CSS ファイルから数えられてしまうので、完全な URL にする
  picture path = "url(\"" <> addressOf path <> "\")"

-- | 単語の一覧とやさしい語を、同時に読む。
loadWords :: Config -> Aff (Either (Array String) Words)
loadWords { dictionary: { wordList, easyWordList }, tiles } = runExceptT do
  { source, easy } <- sequential ({ source: _, easy: _ } <$> parallel (fetch wordList) <*> parallel (fetch easyWordList))
  dictionary <- except (lmap (\e -> [ fill messages.inDictionary [ Tuple "path" wordList, Tuple "problem" (Dictionary.describeError e) ] ]) (Dictionary.parse tiles source))
  pure { dictionary, plain: Dictionary.withoutSmall tiles dictionary, easy: Set.fromFoldable (Dictionary.lines easy) }

-- | 選んだときに待たせず、通信が切れても使えるよう、すべての絵柄を先に読んでおく。
-- | 読めなかった絵柄は、地の色だけになる。
loadPictures :: Config -> Effect Unit
loadPictures { backgrounds, surfaces, designs } =
  keepPictures (map addressOf (Array.mapMaybe _.image backgrounds <> map _.image surfaces <> map _.image designs))

-- | 作った単語の意味、短く書き直した説明、よみを付けるための表を、同時に読む。なくても遊べるので、失敗しても誤りにはしない。
-- | 表だけが読めなければ、よみのない意味を出す。短い説明だけが読めなければ、今の説明から作る。
loadMeanings :: Config -> Aff Glossary
loadMeanings { dictionary: { meaningList, briefList, joyoList, rubyList, meaningSources } } = sequential $
  ready <$> reading meaningList <*> reading briefList <*> reading joyoList <*> reading rubyList
  where
  reading = parallel <<< runExceptT <<< fetch
  ready meanings briefs joyo words = either (const Unavailable) (Ready <<< Meanings.parse meaningSources (Ruby.read (orEmpty joyo) (orEmpty words)) (orEmpty briefs)) meanings
  orEmpty = either (const "") identity

-- | 失敗するかもしれない計算を、読み込みの途中に挟む。
except :: forall a. Either (Array String) a -> ExceptT (Array String) Aff a
except = ExceptT <<< pure

-- | public/ から見た場所のファイルを読む。
fetch :: String -> ExceptT (Array String) Aff String
fetch path = withExceptT Array.singleton $ ExceptT $ Affjax.get ResponseFormat.string (marked path) <#> case _ of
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
