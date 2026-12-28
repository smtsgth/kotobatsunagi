-- | ビルドで中に入れるデータ。public/config/ と違い、遊ぶときに読み込まない。
-- |
-- | - messages(src/messages.json): 設定を読めないときの文。text.json を読めないときにも出せる
-- | - constants(src/constants.json): 乱数の計算に使う数と、保存する場所の名前。変えると、同じ種から
-- |   違う盤面ができ、保存してあるものは読めなくなる
-- | - files(src/files.json): 設定ファイルの場所。vite.config.js も、先に読み始めるために使う
module Core.Bundled
  ( Constants
  , Messages
  , Sources
  , constants
  , files
  , fill
  , messages
  ) where

import Prelude

import Data.Foldable (foldl)
import Data.String (Pattern(..), Replacement(..), replaceAll)
import Data.Tuple (Tuple(..))

-- | noise は音を作る UI/Synth.js だけが使うので、ここにはない。
type Constants =
  { random ::
      { scramble :: Int
      , warmUp :: Int
      , shifts :: { first :: Int, second :: Int, third :: Int }
      }
  , storage :: { prefs :: String, records :: String, game :: String }
  -- | 後から足したルールの設定の、足す前の値。それまでの保存を読むのに使う
  , before :: { keep :: Boolean, directions :: String, place :: { minWordLength :: Int, hand :: Int } }
  -- | 後から足した対戦の設定の、足す前の値。「設定」と途中の対戦の両方に使う
  , beforeVersus :: { passing :: Boolean }
  -- | before のうち、本人の「設定」を引き継ぐときだけ、前の値ではなくこちらを使うもの
  , adopted :: { directions :: String }
  }

-- | 項目名は messages.json と同じにする。過不足はテストで確かめる。{ } の部分は fill で値に置き換える。
type Messages =
  { heading :: String
  , unreadable :: String
  , badStatus :: String
  , inDictionary :: String
  , inFile :: String
  , inField :: String
  , item :: String
  , invalidJson :: String
  , absent :: String
  , wrongType :: String
  , object :: String
  , list :: String
  , text :: String
  , boolean :: String
  , number :: String
  , integer :: String
  , amount :: String
  , atLeast :: String
  , within :: String
  , positive :: String
  , ratio :: String
  , volume :: String
  , radius :: String
  , emptyList :: String
  , oneLetter :: String
  , repeatedId :: String
  , choose :: String
  , notInChoices :: String
  , unknownShape :: String
  , missingDrawing :: String
  , endless :: String
  , unevenRows :: String
  , unknownMark :: String
  , disconnected :: String
  , repeatedLetter :: String
  , noWeight :: String
  , wrongKeyboard :: String
  , tooShortAhead :: String
  , unevenParts :: String
  , unknownInstrument :: String
  , unreadableNote :: String
  , unknownPreset :: String
  , fewSeats :: String
  , unknownParam :: String
  , wrongParams :: String
  , noWords :: String
  , outOfOrder :: String
  , unknownLetter :: String
  }

-- | 設定ファイルごとの値。場所にも、読み込んだ中身にも使う。
type Sources =
  { rules :: String
  , tiles :: String
  , ui :: String
  , text :: String
  , dictionary :: String
  , backgrounds :: String
  , designs :: String
  , surfaces :: String
  , sound :: String
  , versus :: String
  }

foreign import constants :: Constants

-- | public/ から見た、設定ファイルの場所。
foreign import files :: Sources

foreign import messages :: Messages

-- | 文言の {名前} を値に置き換える。
-- | 例: fill "{count}語" [ Tuple "count" "3" ] は「3語」
fill :: String -> Array (Tuple String String) -> String
fill = foldl \text (Tuple name value) -> replaceAll (Pattern ("{" <> name <> "}")) (Replacement value) text
