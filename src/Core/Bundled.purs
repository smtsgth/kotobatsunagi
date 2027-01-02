-- | ビルドで中に入れるデータ。public/config/ と違い、遊ぶときに読み込まない。
-- |
-- | - messages(src/messages.json): 設定を読めないときの文。text.json を読めないときにも出せる
-- | - constants(src/constants.json): 乱数の計算に使う数と、保存する場所の名前。変えると、同じ種から
-- |   違う盤面ができ、保存してあるものは読めなくなる
-- | - files(src/files.json): 設定ファイルの場所。vite.config.js も、先に読み始めるために使う
-- | - limits(src/limits.json): 設定ファイルの書き間違いを見つけるための限り。遊び方を決める値ではない
module Core.Bundled
  ( Constants
  , Limits
  , Messages
  , Sources
  , constants
  , files
  , fill
  , limits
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
  , before :: { keep :: Boolean, shift :: Boolean, rotate :: Boolean, directions :: String, small :: Boolean, place :: { minWordLength :: Int, hand :: Int, filled :: Int } }
  -- | 音量のつまみの段を増やす前の段の数。それまでの保存を読むのに使う
  , beforeVolumeSteps :: Int
  -- | 後から足した対戦の設定の、足す前の値。「設定」と途中の対戦の両方に使う
  , beforeVersus :: { passing :: Boolean }
  -- | before のうち、本人の「設定」を引き継ぐときだけ、前の値ではなくこちらを使うもの
  , adopted :: { directions :: String, small :: Boolean }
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
  , aboveOne :: String
  , ratio :: String
  , volume :: String
  , radius :: String
  , emptyList :: String
  , separator :: String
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

-- | 設定ファイルに書ける値の限り。
-- |
-- | - boardSide: 盤面の1辺のマスの数。選べる大きさは rules.json で決める。ここは、画面が動かなくなるのを防ぐ
-- | - filledPercent: 始めに駒を置いておくマスの割合(%)。空きマスがないと始められないので、100より小さくする
-- | - tileWeight: 駒の出やすさ。合計が整数で表せる範囲に収まるようにする
-- | - scoreExponent: 得点の計算で、文字数を何乗までできるか。大きすぎると整数で表せない
-- | - hitRadius: なぞるときに反応する、マスの中心からの距離。半分(0.5)を超えると、隣のマスに重なる
-- | - loopError: 曲のパートの長さが割り切れるかを調べるときに許す、小数の計算のずれ(拍)
type Limits =
  { boardSide :: Int
  , filledPercent :: Int
  , tileWeight :: Int
  , scoreExponent :: Int
  , hitRadius :: Number
  , loopError :: Number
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
  , display :: String
  }

-- | 中身の意味は Constants の説明にある。
foreign import constants :: Constants

-- | public/ から見た、設定ファイルの場所。
foreign import files :: Sources

-- | 中身の意味は Limits の説明にある。
foreign import limits :: Limits

-- | 設定を読めないときに出す文。値を入れる所は fill で置き換える。
foreign import messages :: Messages

-- | 文言の {名前} を値に置き換える。
-- | 例: fill "{count}語" [ Tuple "count" "3" ] は「3語」
fill :: String -> Array (Tuple String String) -> String
fill = foldl \text (Tuple name value) -> replaceAll (Pattern ("{" <> name <> "}")) (Replacement value) text
