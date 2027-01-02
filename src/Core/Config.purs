-- | 設定の型と、選んだ設定から決まること。ゲームのほかの部分は、設定をこの型だけで扱う。
-- |
-- | JSON から読む処理と検査は Core.Config.Parse にある。
-- | 項目を足すときは、ここの型、Parse の読み方、JSON、README の表の4か所を直す。
module Core.Config
  ( Amount(..)
  , module Decode
  , Background
  , Design
  , Surface
  , BoardShape
  , BoardChoices
  , BoardSize
  , Choices
  , Config
  , Control(..)
  , DictionaryInfo
  , MeaningSource
  , Directions(..)
  , Hand(..)
  , KeyPage
  , Modes
  , PlaceSettings
  , Pos
  , Rules
  , Score
  , Settings
  , Shape
  , Text
  , TileWeight
  , Tiles
  , Ui
  , allowed
  , blank
  , allDirections
  , boardShape
  , mixedDesign
  , controlName
  , controlNamed
  , controls
  , directionsName
  , directionsNamed
  , fits
  , freeLetters
  , inMs
  , less
  , minWordLength
  , notOffered
  , offers
  , refills
  , startingTiles
  , tilesFor
  , withId
  ) where

import Prelude

import Core.Config.Decode (letters) as Decode
import Core.Display (DisplayInfo)
import Core.Sound (Sound)
import Core.Versus (VersusInfo)
import Data.Argonaut.Core (toString)
import Data.Argonaut.Decode (class DecodeJson, JsonDecodeError(..), decodeJson)
import Data.Argonaut.Encode (class EncodeJson, encodeJson)
import Data.Array as Array
import Data.Either (Either(..), note)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (joinWith)
import Data.Tuple (Tuple(..))
import Foreign.Object (Object)
import Foreign.Object as Object

-- ------------------------------------------------------------------ 設定の型

-- | 補充やヒントの数。JSON では、数か "unlimited" で書く。
data Amount = Limited Int | Unlimited

derive instance Eq Amount

instance EncodeJson Amount where
  encodeJson = case _ of
    Limited count -> encodeJson count
    Unlimited -> encodeJson "unlimited"

instance DecodeJson Amount where
  decodeJson json
    | toString json == Just "unlimited" = Right Unlimited
    | otherwise = Limited <$> decodeJson json

instance Show Amount where
  show (Limited n) = "(Limited " <> show n <> ")"
  show Unlimited = "Unlimited"

-- | 1つ使った残り。
less :: Amount -> Amount
less = case _ of
  Limited count -> Limited (max 0 (count - 1))
  Unlimited -> Unlimited

-- | 置く操作で、始めに持つ駒。JSON では、数か "all" で書く。
-- |
-- | - Drawn: 出やすさに合わせて引いた駒を、この数だけ
-- | - OneEach: すべての文字を1個ずつ
data Hand = Drawn Int | OneEach

derive instance Eq Hand

instance EncodeJson Hand where
  encodeJson = case _ of
    Drawn count -> encodeJson count
    OneEach -> encodeJson "all"

instance DecodeJson Hand where
  decodeJson json
    | toString json == Just "all" = Right OneEach
    | otherwise = Drawn <$> decodeJson json

instance Show Hand where
  show (Drawn n) = "(Drawn " <> show n <> ")"
  show OneEach = "OneEach"

-- | 遊び方の操作。増やすと、対応が要る場所をコンパイラーが教える(controls の一覧だけは手で足す)。
-- |
-- | - Trace: 隣り合う駒をなぞる
-- | - Swap: 隣の駒と入れ替え、並んだ単語を自動で判定する
-- | - Place: 空きマスに駒を置く
data Control = Trace | Swap | Place

derive instance Eq Control

instance EncodeJson Control where
  encodeJson = encodeJson <<< controlName

instance DecodeJson Control where
  decodeJson json = decodeJson json >>= controlNamed >>> note (UnexpectedValue json)

instance Show Control where
  show = controlName

-- | 設定ファイル、保存、CSS のクラス、コマンドの引数で使う名前。
controlName :: Control -> String
controlName = case _ of
  Trace -> "trace"
  Swap -> "swap"
  Place -> "place"

-- | 名前から操作を選ぶ。知らない名前なら Nothing。
controlNamed :: String -> Maybe Control
controlNamed name = Array.find (\control -> controlName control == name) controls

-- | すべての操作。
controls :: Array Control
controls = [ Trace, Swap, Place ]

-- | 「隣と入替え」と置く操作で、一直線に並んだ文字を読む向き。
-- |
-- | - Straight: 横は左から右、縦は上から下
-- | - Diagonal: Straight に、左から右へ読む斜めを足したもの
-- | - AllWays: Diagonal に、その逆向きを足した8方向
data Directions = Straight | Diagonal | AllWays

derive instance Eq Directions

instance EncodeJson Directions where
  encodeJson = encodeJson <<< directionsName

instance DecodeJson Directions where
  decodeJson json = decodeJson json >>= directionsNamed >>> note (UnexpectedValue json)

instance Show Directions where
  show = directionsName

-- | 設定ファイルと保存で使う名前。
directionsName :: Directions -> String
directionsName = case _ of
  Straight -> "straight"
  Diagonal -> "diagonal"
  AllWays -> "all"

-- | 名前から向きを選ぶ。知らない名前なら Nothing。
directionsNamed :: String -> Maybe Directions
directionsNamed name = Array.find (\one -> directionsName one == name) allDirections

-- | すべての向きの選び方。
allDirections :: Array Directions
allDirections = [ Straight, Diagonal, AllWays ]

-- | 盤面の、横(columns)と縦(rows)のマスの数。
type BoardSize = { columns :: Int, rows :: Int }

-- | 列は左から、段は下から、どちらも 0 から数える。
type Pos = { column :: Int, row :: Int }

-- | 長方形から missing のマスを除いた形。
type BoardShape = { size :: BoardSize, missing :: Array Pos }

-- | 選べる形。同じ名前で、いくつかの大きさに描く。描いていない大きさは boardShape が引き伸ばす。
type Shape = { id :: String, name :: String, drawings :: Array BoardShape }

-- | 遊ぶ人が選べるルール。1回のプレイの間は変わらない。
type Settings =
  { control :: Control
  , timeLimitSeconds :: Maybe Int
  , refill :: Amount
  , board :: BoardSize
  -- | Shape の id。Nothing は長方形
  , shape :: Maybe String
  -- | なぞる操作の最短の長さ
  , minWordLength :: Int
  , hints :: Amount
  -- | 単語になった駒を、消さずに盤面に残すか
  , keep :: Boolean
  -- | 置くと行か列がずれるマスを作るか。置く操作だけが使う
  , shift :: Boolean
  -- | 置くと周りの8マスが回るマスを作るか。置く操作だけが使う
  , rotate :: Boolean
  -- | 一直線に並んだ文字を読む向き。なぞる操作では使わない
  , directions :: Directions
  -- | 小さい「っゃゅょ」の駒を使うか。使わなくても、大きい「つやゆよ」では代えられない
  , small :: Boolean
  , place :: PlaceSettings
  }

-- | 置く操作だけの設定。ほかの操作の最短の長さとは、別に選ぶ。
-- |
-- | - filled: 始めに駒を置いておくマスの割合(%)。小数の計算のずれを避けるため、整数で持つ
type PlaceSettings = { minWordLength :: Int, hand :: Hand, filled :: Int }

-- | ルールの設定の画面に並べる選択肢。
-- | 手持ちは、並べた値(hands)のほかに、1個から mostHand 個までの好きな数を選べる。
-- | 始めに駒を置いておくマスの割合(filled)は、least から most まで1%ずつ選べる。
type Choices =
  { control :: Array Control
  , timeLimitSeconds :: Array (Maybe Int)
  , refill :: Array Amount
  , board :: BoardChoices
  , shape :: Array (Maybe String)
  , minWordLength :: Array Int
  , hints :: Array Amount
  , keep :: Array Boolean
  , shift :: Array Boolean
  , rotate :: Array Boolean
  , directions :: Array Directions
  , small :: Array Boolean
  , place :: { minWordLength :: Array Int, mostHand :: Int, hands :: Array Hand, filled :: { least :: Int, most :: Int } }
  }

-- | 盤面の大きさの選び方。縦と横を least から most まで1マスずつ選べ、
-- | よく使う大きさは presets からすぐに選べる。
type BoardChoices = { least :: Int, most :: Int, presets :: Array BoardSize }

-- | 操作ごとの決まり。なぞる操作と置く操作の最短の長さは、遊ぶ人が選ぶので、ここにはない。
-- |
-- | - hintLetters: ヒントで光らせる、単語の最初の文字の数
-- | - maxChain: 1手で続けて消える回数の上限
-- | - redraws: 始めの盤面や補充の駒で単語が並ぶとき、並ばない文字を選び出す前に、引き直してみる回数
-- | - shiftRatio: 「ずらすマス」の設定で、始めの空きマスのうち、ずらすマスにする割合
-- | - rotateRatio: 「回すマス」の設定で、始めの空きマスのうち、回すマスにする割合
-- | - turnSizes: 回すマスが回す範囲の、1辺のマスの数。マスごとに、この中のどれかになる
-- | - lettersPerGap: 好きな文字を置くときに置ける数。最初の空きマス1つ当たり
type Modes =
  { trace :: { hintLetters :: Int }
  , swap :: { minWordLength :: Int, maxChain :: Int, redraws :: Int }
  , place :: { lettersPerGap :: Number, shiftRatio :: Number, rotateRatio :: Number, turnSizes :: Array Int }
  }

-- | 得点は、文字数の exponent 乗に coefficient を掛けたもの。
type Score = { exponent :: Int, coefficient :: Int }

-- | rules.json の中身。
type Rules =
  { defaults :: Settings
  , choices :: Choices
  , shapes :: Array Shape
  , modes :: Modes
  , maxWordLength :: Int
  , score :: Score
  , allowRepeatedWords :: Boolean
  -- | 設定の組み合わせごとに残す記録の数
  , recordCount :: Int
  -- | 始めの盤面を作り直す回数の上限。条件に合う盤面が見つからなくても、ここで止める
  , dealAttempts :: Int
  -- | 残りの手を数えるのを、ここで止める。大きな盤面で1手ごとに待たせないため
  , countLimit :: Int
  }

-- | 駒の文字と、出やすさ。weight が2倍なら2倍出やすい。
type TileWeight = { letter :: String, weight :: Int }

-- | 好きな文字を選ぶ一覧の1枚。段ごとに文字を並べ、「・」は何も置かない。
type KeyPage = { label :: String, rows :: Array String }

-- | KeyPage と、遊び方の図(text.json の figure…)で、文字のない所に書く印。
blank :: String
blank = "・"

-- | tiles.json の中身。
-- |
-- | - tiles: 駒の文字と、出やすさ
-- | - plain: 小さい「っゃゅょ」を使わないときの、駒の文字と出やすさ
-- | - small: 大きい文字とは別の駒にする小さい文字と、その大きい文字
-- | - enlarge: 駒にない小さい文字と、代わりに使う大きい文字
type Tiles =
  { tiles :: Array TileWeight
  , plain :: Array TileWeight
  , small :: Object String
  , enlarge :: Object String
  , keyboard :: Array KeyPage
  }

-- | ui.json の中身。Ms は1000分の1秒、Px は画面上の長さ。
type Ui =
  -- | 入れ替えたり置いたりした後の間
  { moveMs :: Int
  -- | 単語の駒が消える時間
  , vanishMs :: Int
  -- | 上の駒が落ちる時間
  , fallMs :: Int
  -- | 作れなかったときに震える時間
  , shakeMs :: Int
  -- | 欄に収まらない意味を、続きに切り替えるまでの時間。表示時間を選んでいないときに使う
  , turnMs :: Int
  -- | 時計を進める間隔
  , tickMs :: Int
  -- | 1回に進める時間の上限。端末が眠っていた間や、時計が直された分を数えない
  , maxTickMs :: Int
  , minTilePx :: Int
  , maxTilePx :: Int
  -- | 縮小と拡大をしたときの、駒の大きさの下限と上限
  , zoomMinTilePx :: Int
  , zoomMaxTilePx :: Int
  -- | ボタンで1度に拡大する倍率
  , zoomStep :: Number
  -- | ボタン1度分の拡大や縮小になる、ホイールの動き
  , zoomWheelPx :: Int
  -- | なぞるときに反応する、マスの中心からの距離。マスの幅に対する比
  , hitRadius :: Number
  -- | 速くなぞったときに、1マス当たり何点を調べるか
  , tracePointsPerCell :: Int
  -- | 手持ちの1段に並べる数と、段の数の上限。収まらない分は横にスクロールする
  , handColumns :: Int
  , handRows :: Int
  -- | 大きな盤面で、見えている範囲の外側にも描いておくマスの数
  , spareCells :: Int
  -- | 盤面のどこが見えているかを測るまでの間に、描いておく縦と横のマスの数
  , firstCells :: Int
  -- | 矢印のボタンで1度に動かす、見えている幅に対する割合
  , panRatio :: Number
  -- | 矢印のボタンで動かし終わるまでの時間。その間にまた押すと、行き先を足す
  , panMs :: Int
  -- | 駒の柄を取り混ぜるとき、1回りごとにずらす数
  , designShift :: Int
  -- | 「取り混ぜ」の見本に並べる柄の数
  , designSamples :: Int
  -- | 簡素な意味の1つを収める行の数と、そのために小さくする文字の下限(px)
  , briefRows :: Int
  , briefLeastPx :: Int
  }

-- | text.json の中身。画面に出す文言で、{ } の部分は Core.Bundled の fill が値に置き換える。
-- | 項目名と並びは JSON と同じにする。ここに足すだけで、足りなければ誤りになる。
type Text =
  -- 題名と、どこでも使うボタン
  { title :: String
  , start :: String
  , resume :: String
  , close :: String
  , yes :: String
  , no :: String
  -- | 語を並べるときの区切りと、日付の書き方
  , separator :: String
  , date :: String
  , toTitle :: String
  -- | 始めるボタンを押したのに、単語の一覧がまだ届いていないとき
  , loadingWords :: String
  -- プレイ中の数値とボタン
  -- | 1人のプレイで、得点表に出す名前
  , you :: String
  , score :: String
  , best :: String
  , timeLeft :: String
  , wordCount :: String
  , refillLeft :: String
  , refillUnlimited :: String
  , placesLeft :: String
  , wordsLeft :: String
  , wordsLeftMany :: String
  , swapsLeft :: String
  , swapsLeftMany :: String
  , panLeft :: String
  , panRight :: String
  , panUp :: String
  , panDown :: String
  , zoomIn :: String
  , zoomOut :: String
  , hint :: String
  , hintUnlimited :: String
  , pause :: String
  -- プレイ中のひとこと。始めたとき、ヒント、作れたとき、受け付けなかったとき
  , hintTrace :: String
  , hintSwap :: String
  , hintPlace :: String
  , hintWrite :: String
  , hintFound :: String
  , hintSwapFound :: String
  , hintPlaceFound :: String
  , hintWriteFound :: String
  , hintNone :: String
  , made :: String
  , notInDictionary :: String
  , alreadyUsed :: String
  -- 作った単語の意味
  , meaningOpening :: String
  , meaning :: String
  , meaningQuoted :: String
  , meaningFormsOnly :: String
  , meaningNone :: String
  , meaningLoading :: String
  , meaningFailed :: String
  , tooShort :: String
  , tooLong :: String
  , invalidPath :: String
  , noWord :: String
  , notNeighbours :: String
  , occupied :: String
  -- 中断と確認
  , menuHeading :: String
  , backToPlay :: String
  , quit :: String
  , restart :: String
  , confirmRestart :: String
  , confirmQuit :: String
  , confirmDiscard :: String
  -- 結果と記録
  , overHeading :: String
  , quitHeading :: String
  , timeUpHeading :: String
  , newBest :: String
  , usedRules :: String
  , resultWords :: String
  , resultNoWords :: String
  , again :: String
  , records :: String
  , noRecords :: String
  , recordLine :: String
  -- ルールの設定
  , rulesHeading :: String
  , openRules :: String
  , closeRules :: String
  , cancelRules :: String
  , resetRules :: String
  , control :: String
  , controlTrace :: String
  , controlSwap :: String
  , controlPlace :: String
  , timeLimit :: String
  , timeLimitNone :: String
  , timeLimitMinutes :: String
  , timeLimitSeconds :: String
  , refill :: String
  , refillNone :: String
  , refillCount :: String
  , refillUnlimitedChoice :: String
  , refillNeedsTime :: String
  , refillNoneForPlace :: String
  , refillUnused :: String
  , refillLocked :: String
  , board :: String
  , boardSize :: String
  , boardColumns :: String
  , boardRows :: String
  , shape :: String
  , shapeRectangle :: String
  , minWordLength :: String
  , minWordLengthCount :: String
  , minWordLengthFixed :: String
  , keep :: String
  , keepOff :: String
  , keepOn :: String
  , shift :: String
  , shiftOff :: String
  , shiftOn :: String
  , shiftNote :: String
  , rotate :: String
  , rotateOff :: String
  , rotateOn :: String
  , rotateNote :: String
  , directions :: String
  , directionsStraight :: String
  , directionsDiagonal :: String
  , directionsAll :: String
  , small :: String
  , smallOn :: String
  , smallOff :: String
  , smallNote :: String
  , hand :: String
  , handCount :: String
  , handOneEach :: String
  , handSize :: String
  , handUnused :: String
  , filled :: String
  , filledPercent :: String
  , filledCount :: String
  , filledNote :: String
  , hints :: String
  , hintsNone :: String
  , hintsCount :: String
  , hintsUnlimited :: String
  -- 設定
  , prefs :: String
  , sound :: String
  , soundOn :: String
  , soundOff :: String
  , soundVolume :: String
  , music :: String
  , musicOff :: String
  , musicAll :: String
  , musicVolume :: String
  , design :: String
  , designMixed :: String
  , surface :: String
  , background :: String
  -- 表示の位置と行の数。part… は表示の名前、place… は置く所
  , display :: String
  , displayNote :: String
  , displayPlace :: String
  , displayRows :: String
  , displaySeconds :: String
  , displayReset :: String
  , partCounts :: String
  , partHand :: String
  , partHandNote :: String
  , partScore :: String
  , partScoreNote :: String
  , partMeaning :: String
  , partMeaningNote :: String
  , placeAuto :: String
  , placeHeader :: String
  , placeTop :: String
  , placeAbove :: String
  , placeBelow :: String
  , placeBottom :: String
  , rowsAuto :: String
  , rowsCount :: String
  , secondsAlways :: String
  , secondsChosen :: String
  , secondsLength :: String
  , secondsCount :: String
  , secondsLess :: String
  , secondsMore :: String
  , turnAlways :: String
  , turnChosen :: String
  , brief :: String
  , briefOff :: String
  , briefOn :: String
  , briefNote :: String
  , meaningSources :: String
  , meaningSourcesNote :: String
  , clearRecords :: String
  , confirmClear :: String
  , cleared :: String
  -- 遊び方。figure… は図で、書き方は UI.Text の figure にある
  , howTo :: String
  , howToTrace :: String
  , howToSwap :: String
  , howToPlace :: String
  , howToWrite :: String
  , howToStraight :: String
  , howToDiagonal :: String
  , howToAll :: String
  , howToTogether :: String
  , howToVanish :: String
  , howToKeep :: String
  , howToShift :: String
  , howToRotate :: String
  , howToKeepTrace :: String
  , howToFall :: String
  , howToHand :: String
  , howToHandOnly :: String
  , howToPan :: String
  , howToPanPlace :: String
  , howToZoom :: String
  , howToSmall :: String
  , howToNoSmall :: String
  , howToEnd :: String
  , howToEndPlace :: String
  , howToEndWrite :: String
  , figureTraceBefore :: String
  , figureTraceAfter :: String
  , figureSwapBefore :: String
  , figureSwapAfter :: String
  , figurePlaceBefore :: String
  , figurePlaceAfter :: String
  , figureFallBefore :: String
  , figureFallAfter :: String
  -- 対戦の設定
  , versus :: String
  , versusHeading :: String
  , versusStart :: String
  , versusFew :: String
  , seat :: String
  , seatVacant :: String
  , seatHuman :: String
  , seatCpu :: String
  , seatName :: String
  , seatUnnamed :: String
  , order :: String
  , orderSeats :: String
  , orderShuffled :: String
  , passingOn :: String
  , passingOff :: String
  , turnTime :: String
  , goal :: String
  , goalNone :: String
  , goalPoints :: String
  -- CPU の考え方
  , mind :: String
  , mindHeading :: String
  , mindPreset :: String
  , mindReset :: String
  , mindChanged :: String
  , mindDone :: String
  -- 対戦中と結果
  , turnOf :: String
  , thinking :: String
  , pass :: String
  , passed :: String
  , turnTimeUp :: String
  , turnLeft :: String
  , winner :: String
  , draw :: String
  , place :: String
  , allPassed :: String
  , allLate :: String
  , goalReached :: String
  , confirmQuitVersus :: String
  , howToVersus :: String
  , howToPass :: String
  , howToNoPass :: String
  }

-- | 駒の柄。絵柄は color の上に、駒の大きさに合わせて広げる。
type Design = { id :: String, name :: String, color :: String, image :: String }

-- | 駒の柄を取り混ぜるときに、番号 id の駒に使う柄が、一覧の何番目か(0から)。
-- | 番号の順に柄を1つずつ使い、一覧の終わりまで来たら先頭に戻る。戻るたびに designShift だけずらすのは、
-- | 盤面の列の数が柄の数で割り切れるときに、同じ列に同じ柄が並ばないようにするため。
mixedDesign :: { designs :: Int, designShift :: Int } -> Int -> Int
mixedDesign { designs, designShift } id = (id + id / designs * designShift) `mod` designs

-- | 盤面の柄。絵柄は color の上に、1マスに1枚ずつ敷く。line はマスの境の線、rim は外側の縁の色。
type Surface =
  { id :: String
  , name :: String
  , color :: String
  , line :: String
  , rim :: String
  , image :: String
  }

-- | 画面の背景。絵柄は color の上に敷き詰める。
type Background =
  { id :: String
  , name :: String
  , color :: String
  -- | 文字や結果をのせる板の色
  , panel :: String
  -- | 背景と板の上の文字の色。明るい背景では濃い色にする
  , ink :: String
  -- | ボタンの文字の色。ボタンの地はいつもクリーム色
  , button :: String
  , image :: Maybe String
  }

-- | 単語の一覧の場所。判定に使うもの、ヒントで先に選ぶやさしい語、作った単語の意味。
type DictionaryInfo =
  { wordList :: String
  , easyWordList :: String
  , meaningList :: String
  , joyoList :: String
  , rubyList :: String
  , meaningSources :: Array MeaningSource
  }

-- | 引用した意味の出典。mark は、意味の一覧で出典を表す1文字。
type MeaningSource =
  { mark :: String
  , name :: String
  , url :: String
  , license :: String
  , licenseUrl :: String
  }

-- | すべての設定。
type Config =
  { rules :: Rules
  , tiles :: Tiles
  , ui :: Ui
  , text :: Text
  , dictionary :: DictionaryInfo
  , backgrounds :: Array Background
  , designs :: Array Design
  , surfaces :: Array Surface
  , sound :: Sound
  , versus :: VersusInfo
  , display :: DisplayInfo
  }

-- ------------------------------------------------------- 選んだ設定から決まること

-- | 制限時間がないと終わらないので、補充の無制限は選べない。
allowed :: Settings -> Amount -> Boolean
allowed settings refill = refill /= Unlimited || settings.timeLimitSeconds /= Nothing

-- | 秒をミリ秒に直す。設定は秒で書き、時計はミリ秒で数える。
inMs :: Int -> Int
inMs seconds = seconds * 1000

-- | 一覧の中から、id が同じものを探す。
withId :: forall id r. Eq id => id -> Array { id :: id | r } -> Maybe { id :: id | r }
withId id = Array.find (\option -> option.id == id)

-- | 選んだ大きさと形の盤面。
-- | その大きさの絵がなければ、中に収まる最も大きな絵を、縦横それぞれに引き伸ばす。
boardShape :: Rules -> Settings -> BoardShape
boardShape rules { board, shape } = fromMaybe { size: board, missing: [] } do
  id <- shape
  { drawings } <- withId id rules.shapes
  drawing <- Array.last (Array.sortWith area (Array.filter (fits board) drawings))
  pure { size: board, missing: Array.filter (lacks drawing) everyPos }
  where
  area { size } = size.columns * size.rows
  everyPos = do
    row <- Array.range 0 (board.rows - 1)
    column <- Array.range 0 (board.columns - 1)
    pure { column, row }

  lacks { size, missing } { column, row } =
    Array.elem { column: source size.columns board.columns column, row: source size.rows board.rows row } missing
  -- 引き伸ばした後の index 番目のマスの中心が、元の絵では何番目のマスに当たるか
  source drawn stretched index = (2 * index + 1) * drawn / (2 * stretched)

-- | 絵が、その大きさの盤面に収まるか。
fits :: BoardSize -> BoardShape -> Boolean
fits board { size } = size.columns <= board.columns && size.rows <= board.rows

-- | 駒の補充を使う遊び方か。落ちる駒がなければ、置く操作のほかでは盤面に空きができない。
refills :: Settings -> Boolean
refills settings = settings.control == Place || not settings.keep

-- | 手持ちを使わず、好きな文字を選んで置く遊び方か。
-- | 全文字を1個ずつ持つときは、補充がなくても、持っている駒を置く。
freeLetters :: Settings -> Boolean
freeLetters settings = settings.control == Place && settings.refill == Limited 0 && settings.place.hand /= OneEach

-- | 置く操作で、始めに置いておく駒の数。room は、欠けを除いた盤面のマスの数。
-- | 端数は切り捨てる。小さな盤面で割合も小さいと 0 になってしまうので、そのときは1個にする。
-- | 例: 30マスの5%は1.5なので1個、50%は15個。0% と書いたときだけ、駒のない盤面から始まる。
startingTiles :: Settings -> Int -> Int
startingTiles { place: { filled } } room
  | filled == 0 = 0
  | otherwise = max 1 (room * filled / 100)

-- | その設定で使う駒。小さい「っゃゅょ」を使わなければ、駒からも、文字を選ぶ一覧からも除く。
tilesFor :: Settings -> Tiles -> Tiles
tilesFor { small } tiles
  | small = tiles
  | otherwise = tiles { tiles = tiles.plain, keyboard = map without tiles.keyboard }
      where
      isSmall letter = Object.member letter tiles.small
      without { label, rows } =
        { label: joinWith "" (Array.filter (not <<< isSmall) (Decode.letters label))
        , rows: map (joinWith "") (narrow (map (map (\letter -> if isSmall letter then blank else letter) <<< Decode.letters) rows))
        }
      -- 小さい文字だけが並んでいた右端の列は、詰める
      narrow rows = if Array.all (\row -> Array.last row == Just blank) rows then map (Array.dropEnd 1) rows else rows

-- | 保存してあった設定が、今の選択肢にすべてあるか。
offers :: Rules -> Settings -> Boolean
offers { choices } settings = Array.null (notOffered choices settings) && allowed settings settings.refill

-- | 選択肢にない値になっている項目の名前。
notOffered :: Choices -> Settings -> Array String
notOffered choices settings = Array.mapMaybe (\(Tuple name offered) -> if offered then Nothing else Just name)
  [ Tuple "control" (Array.elem settings.control choices.control)
  , Tuple "timeLimitSeconds" (Array.elem settings.timeLimitSeconds choices.timeLimitSeconds)
  , Tuple "refill" (Array.elem settings.refill choices.refill)
  , Tuple "board" (between choices.board.least choices.board.most settings.board.columns && between choices.board.least choices.board.most settings.board.rows)
  , Tuple "shape" (Array.elem settings.shape choices.shape)
  , Tuple "minWordLength" (Array.elem settings.minWordLength choices.minWordLength)
  , Tuple "hints" (Array.elem settings.hints choices.hints)
  , Tuple "keep" (Array.elem settings.keep choices.keep)
  , Tuple "shift" (Array.elem settings.shift choices.shift)
  , Tuple "rotate" (Array.elem settings.rotate choices.rotate)
  , Tuple "directions" (Array.elem settings.directions choices.directions)
  , Tuple "small" (Array.elem settings.small choices.small)
  , Tuple "place" (Array.elem settings.place.minWordLength choices.place.minWordLength && handOffered && filledOffered)
  ]
  where
  handOffered = case settings.place.hand of
    Drawn count -> between 1 choices.place.mostHand count
    OneEach -> Array.elem OneEach choices.place.hands
  filledOffered = between choices.place.filled.least choices.place.filled.most settings.place.filled

-- | その設定で単語とみなす、最短の長さ。
minWordLength :: Rules -> Settings -> Int
minWordLength rules settings = case settings.control of
  Trace -> settings.minWordLength
  Swap -> rules.modes.swap.minWordLength
  Place -> settings.place.minWordLength
