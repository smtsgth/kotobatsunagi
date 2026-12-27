-- | 設定ファイル(public/config/ の JSON)の型と検査。
-- |
-- | - 前半は、読み終えた設定の型。ゲームのほかの部分は、この型だけを見る。
-- | - 中ほどは、JSON を調べて型に直す関数。項目が足りないとき、型が違うとき、組み合わせが
-- |   おかしいときは、ファイル名と項目名つきの誤りを返す。足りない値を黙って補うことはしない。
-- | - 最後は、選んだ設定から決まることを答える関数。
-- |
-- | ファイルの読み方はブラウザと Node.js で違うので、読む関数を受け取る(readSources)。
-- | 項目を足すときは、型、その parse 関数、JSON、README の表の4か所を直す。
module Core.Config
  ( Amount(..)
  , module Decode
  , Background
  , Design
  , Surface
  , BoardShape
  , BoardSize
  , Choices
  , Config
  , Control(..)
  , DictionaryInfo
  , KeyPage
  , Modes
  , Pos
  , Rules
  , Score
  , Settings
  , Shape
  , Sources
  , Text
  , TileWeight
  , Tiles
  , Ui
  , allowed
  , boardShape
  , configPaths
  , controlName
  , controlNamed
  , freeLetters
  , minWordLength
  , offers
  , parseBackgrounds
  , parseDesigns
  , parseSurfaces
  , parseConfig
  , parseDictionaryInfo
  , parseRules
  , parseText
  , parseTiles
  , parseUi
  , readSources
  ) where

import Prelude

import Core.Config.Decode (ConfigError(..), Decoder, Location, Problem(..), array, atLeast, boolean, check, child, key, nullable, number, object, oneLetter, parseFile, string, strings, within)
import Core.Config.Decode (ConfigError(..), Location, Problem(..), describeError) as Decode
import Core.Sound (Sound, parseSound)
import Data.Argonaut.Core (toNumber, toString)
import Data.Argonaut.Core as Json
import Data.Argonaut.Decode (class DecodeJson, JsonDecodeError(..), decodeJson)
import Data.Argonaut.Encode (class EncodeJson, encodeJson)
import Data.Array as Array
import Data.Either (Either(..), either, note)
import Data.Foldable (sum)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Ord (abs)
import Data.String (Pattern(..), split)
import Data.String.CodePoints as String
import Data.Traversable (traverse)
import Data.TraversableWithIndex (traverseWithIndex)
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

-- | 遊び方の操作。増やすと、対応が要る場所をコンパイラーが教える(controlNamed の一覧だけは手で足す)。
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

controlNamed :: String -> Maybe Control
controlNamed name = Array.find (\control -> controlName control == name) [ Trace, Swap, Place ]

type BoardSize = { columns :: Int, rows :: Int }

-- | 列は左から、段は下から、どちらも 0 から数える。
type Pos = { column :: Int, row :: Int }

-- | 長方形から missing のマスを除いた形。
type BoardShape = { size :: BoardSize, missing :: Array Pos }

-- | 選べる形。同じ名前で、盤面の大きさごとに描く。
type Shape = { id :: String, name :: String, drawings :: Array BoardShape }

-- | 遊ぶ人が選べるルール。1回のプレイの間は変わらない。
type Settings =
  { control :: Control
  , timeLimitSeconds :: Maybe Int
  , refill :: Amount
  , board :: BoardSize
  -- | Shape の id。Nothing は長方形
  , shape :: Maybe String
  , minWordLength :: Int
  , hints :: Amount
  }

-- | ルールの設定の画面に並べる選択肢。
type Choices =
  { control :: Array Control
  , timeLimitSeconds :: Array (Maybe Int)
  , refill :: Array Amount
  , board :: Array BoardSize
  , shape :: Array (Maybe String)
  , minWordLength :: Array Int
  , hints :: Array Amount
  }

-- | 操作ごとの決まり。なぞる操作の最短の長さは、遊ぶ人が選ぶので、ここにはない。
-- |
-- | - hintLetters: ヒントで光らせる、単語の最初の文字の数
-- | - handSize: 手持ちの駒の数
-- | - filledRatio: 始めに駒を置いておくマスの割合
-- | - lettersPerGap: 好きな文字を置くときに置ける数。最初の空きマス1つ当たり
type Modes =
  { trace :: { hintLetters :: Int }
  , swap :: { minWordLength :: Int }
  , place :: { minWordLength :: Int, handSize :: Int, filledRatio :: Number, lettersPerGap :: Number }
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
  }

-- | 駒の文字と、出やすさ。weight が2倍なら2倍出やすい。
type TileWeight = { letter :: String, weight :: Int }

-- | 好きな文字を選ぶ一覧の1枚。段ごとに文字を並べ、「・」は何も置かない。
type KeyPage = { label :: String, rows :: Array String }

-- | tiles.json の中身。enlarge は、小さい文字から、代わりに使う大きい文字への対応表。
type Tiles =
  { tiles :: Array TileWeight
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
  -- | 時計を進める間隔
  , tickMs :: Int
  -- | 1回に進める時間の上限。端末が眠っていた間や、時計が直された分を数えない
  , maxTickMs :: Int
  , minTilePx :: Int
  , maxTilePx :: Int
  -- | なぞるときに反応する、マスの中心からの距離。マスの幅に対する比
  , hitRadius :: Number
  -- | 速くなぞったときに、1マス当たり何点を調べるか
  , tracePointsPerCell :: Int
  }

-- | text.json の中身。画面に出す文言で、{ } の部分は UI.Text の fill が値に置き換える。
-- | 項目名は JSON と同じにする。ここに足すだけで、足りなければ誤りになる。
type Text =
  { title :: String
  , score :: String
  , wordCount :: String
  , refillLeft :: String
  , refillUnlimited :: String
  , restart :: String
  , quit :: String
  , hintTrace :: String
  , hintSwap :: String
  , hintPlace :: String
  , made :: String
  , notInDictionary :: String
  , alreadyUsed :: String
  , tooShort :: String
  , tooLong :: String
  , invalidPath :: String
  , noWord :: String
  , notNeighbours :: String
  , occupied :: String
  , wordsLeft :: String
  , swapsLeft :: String
  , start :: String
  , openRules :: String
  , closeRules :: String
  , resetRules :: String
  , rulesHeading :: String
  , control :: String
  , controlTrace :: String
  , controlSwap :: String
  , controlPlace :: String
  , refill :: String
  , refillUnlimitedChoice :: String
  , refillNone :: String
  , refillCount :: String
  , board :: String
  , boardSize :: String
  , shape :: String
  , shapeRectangle :: String
  , minWordLength :: String
  , minWordLengthCount :: String
  , minWordLengthFixed :: String
  , confirmRestart :: String
  , confirmQuit :: String
  , yes :: String
  , no :: String
  , overHeading :: String
  , quitHeading :: String
  , resultWords :: String
  , resultNoWords :: String
  , again :: String
  , toTitle :: String
  , resume :: String
  , hint :: String
  , hintUnlimited :: String
  , hintFound :: String
  , hintSwapFound :: String
  , hintPlaceFound :: String
  , hintNone :: String
  , pause :: String
  , menuHeading :: String
  , backToPlay :: String
  , best :: String
  , newBest :: String
  , timeLeft :: String
  , timeUpHeading :: String
  , records :: String
  , noRecords :: String
  , recordLine :: String
  , timeLimit :: String
  , timeLimitNone :: String
  , timeLimitMinutes :: String
  , timeLimitSeconds :: String
  , hints :: String
  , hintsNone :: String
  , hintsCount :: String
  , hintsUnlimited :: String
  , refillNeedsTime :: String
  , usedRules :: String
  , howTo :: String
  , howToTrace :: String
  , howToSwap :: String
  , howToPlace :: String
  , howToFall :: String
  , howToHand :: String
  , howToSmall :: String
  , howToEnd :: String
  , close :: String
  , prefs :: String
  , sound :: String
  , soundOn :: String
  , soundOff :: String
  , clearRecords :: String
  , confirmClear :: String
  , cleared :: String
  , music :: String
  , musicOff :: String
  , musicAll :: String
  , soundVolume :: String
  , musicVolume :: String
  , design :: String
  , designMixed :: String
  , surface :: String
  , background :: String
  , howToWrite :: String
  , howToEndWrite :: String
  , hintWrite :: String
  , hintWriteFound :: String
  , placesLeft :: String
  , refillNoneForPlace :: String
  , figureTraceBefore :: String
  , figureTraceAfter :: String
  , figureSwapBefore :: String
  , figureSwapAfter :: String
  , figurePlaceBefore :: String
  , figurePlaceAfter :: String
  , figureFallBefore :: String
  , figureFallAfter :: String
  , confirmDiscard :: String
  , howToEndPlace :: String
  }

-- | 駒の柄。絵柄は color の上に、駒の大きさに合わせて広げる。
type Design = { id :: String, name :: String, color :: String, image :: String }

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

-- | 単語の一覧の場所。判定に使うものと、ヒントで先に選ぶやさしい語。
type DictionaryInfo =
  { wordList :: String
  , easyWordList :: String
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
  }

-- | public/ から見た、設定ファイルの場所。
configPaths :: Sources
configPaths =
  { rules: "config/rules.json"
  , tiles: "config/tiles.json"
  , ui: "config/ui.json"
  , text: "config/text.json"
  , dictionary: "config/dictionary.json"
  , backgrounds: "config/backgrounds.json"
  , designs: "config/designs.json"
  , surfaces: "config/surfaces.json"
  , sound: "config/sound.json"
  }

-- | 渡された読み方で、すべての設定ファイルを読む。
readSources :: forall m. Applicative m => (String -> m String) -> m Sources
readSources read =
  { rules: _, tiles: _, ui: _, text: _, dictionary: _, backgrounds: _, designs: _, surfaces: _, sound: _ }
    <$> read configPaths.rules
    <*> read configPaths.tiles
    <*> read configPaths.ui
    <*> read configPaths.text
    <*> read configPaths.dictionary
    <*> read configPaths.backgrounds
    <*> read configPaths.designs
    <*> read configPaths.surfaces
    <*> read configPaths.sound

-- ---------------------------------------------------------- JSON の検査と変換

-- | すべてのファイルを調べ、誤りはファイルごとに最初の1件を集めて返す。
parseConfig :: Sources -> Either (Array ConfigError) Config
parseConfig sources =
  case rules, tiles, ui, text, dictionary, backgrounds, designs, surfaces, sound of
    Right r, Right t, Right u, Right x, Right d, Right b, Right g, Right f, Right s ->
      Right { rules: r, tiles: t, ui: u, text: x, dictionary: d, backgrounds: b, designs: g, surfaces: f, sound: s }
    _, _, _, _, _, _, _, _, _ ->
      Left (errors rules <> errors tiles <> errors ui <> errors text <> errors dictionary <> errors backgrounds <> errors designs <> errors surfaces <> errors sound)
  where
  rules = parseRules sources.rules
  tiles = parseTiles sources.tiles
  ui = parseUi sources.ui
  text = parseText sources.text
  dictionary = parseDictionaryInfo sources.dictionary
  backgrounds = parseBackgrounds sources.backgrounds
  designs = parseDesigns sources.designs
  surfaces = parseSurfaces sources.surfaces
  sound = parseSound configPaths.sound sources.sound

  errors :: forall a. Either ConfigError a -> Array ConfigError
  errors = either Array.singleton (const [])

-- | 操作、選択肢、盤面の形、得点など、遊びの決まりを読む。
parseRules :: String -> Either ConfigError Rules
parseRules = parseFile configPaths.rules \at json -> do
  maxWordLength <- key "maxWordLength" (atLeast 1) at json
  defaults <- key "defaults" (settings maxWordLength) at json
  choices <- key "choices" (choicesOf maxWordLength) at json
  shapes <- key "shapes" (array shapeOf) at json
  modes <- key "modes" (modesOf maxWordLength) at json
  score <- key "score" scoreOf at json
  allowRepeatedWords <- key "allowRepeatedWords" boolean at json
  recordCount <- key "recordCount" (atLeast 1) at json
  dealAttempts <- key "dealAttempts" (atLeast 1) at json
  let
    -- 初期値が選択肢になければ、設定の画面で何も選ばれていないように見えてしまう
    offered :: forall a. Eq a => String -> a -> Array a -> Either ConfigError Unit
    offered name value options =
      check (Array.elem value options) (child (child at "defaults") name)
        "choices にある値から選んでください"
  offered "control" defaults.control choices.control
  offered "timeLimitSeconds" defaults.timeLimitSeconds choices.timeLimitSeconds
  offered "refill" defaults.refill choices.refill
  offered "board" defaults.board choices.board
  offered "shape" defaults.shape choices.shape
  check (Array.all (\id -> Array.any (\shape -> shape.id == id) shapes) (Array.catMaybes choices.shape))
    (child (child at "choices") "shape")
    "shapes にある id から選んでください"
  check (Array.all (\{ drawings } -> Array.sort (map _.size drawings) == Array.sort choices.board) shapes)
    (child at "shapes")
    "drawings には、choices.board の大きさごとに1つずつ描いてください"
  offered "minWordLength" defaults.minWordLength choices.minWordLength
  offered "hints" defaults.hints choices.hints
  check (allowed defaults defaults.refill)
    (child (child at "defaults") "refill")
    "無制限にできるのは、timeLimitSeconds があるときだけです"
  pure { defaults, choices, shapes, modes, maxWordLength, score, allowRepeatedWords, recordCount, dealAttempts }
  where
  settings maxWordLength at json = do
    control <- key "control" controlOf at json
    timeLimitSeconds <- key "timeLimitSeconds" (nullable (atLeast 1)) at json
    refill <- key "refill" amount at json
    board <- key "board" boardSize at json
    shape <- key "shape" (nullable string) at json
    shortest <- key "minWordLength" (within 1 maxWordLength) at json
    hints <- key "hints" amount at json
    pure { control, timeLimitSeconds, refill, board, shape, minWordLength: shortest, hints }

  choicesOf maxWordLength at json = do
    control <- key "control" (array controlOf) at json
    timeLimitSeconds <- key "timeLimitSeconds" (array (nullable (atLeast 1))) at json
    refill <- key "refill" (array amount) at json
    board <- key "board" (array boardSize) at json
    shape <- key "shape" (array (nullable string)) at json
    shortest <- key "minWordLength" (array (within 1 maxWordLength)) at json
    hints <- key "hints" (array amount) at json
    pure { control, timeLimitSeconds, refill, board, shape, minWordLength: shortest, hints }

  controlOf at json = string at json >>= controlNamed >>>
    note (ConfigError at (OutOfRange "\"trace\"、\"swap\"、\"place\" のどれかにしてください"))

  modesOf maxWordLength at json = do
    let minimumLength = key "minWordLength" (within 1 maxWordLength)
    trace <- key "trace" (\a j -> { hintLetters: _ } <$> key "hintLetters" (atLeast 1) a j) at json
    swap <- key "swap" (\a j -> { minWordLength: _ } <$> minimumLength a j) at json
    place <- key "place" (placeOf minimumLength) at json
    pure { trace, swap, place }

  placeOf minimumLength at json = do
    minLength <- minimumLength at json
    handSize <- key "handSize" (within 1 10) at json
    filledRatio <- key "filledRatio" number at json
    check (filledRatio >= 0.0 && filledRatio < 1.0) (child at "filledRatio") "0以上1未満にしてください"
    lettersPerGap <- key "lettersPerGap" number at json
    check (lettersPerGap > 0.0) (child at "lettersPerGap") "0より大きくしてください"
    pure { minWordLength: minLength, handSize, filledRatio, lettersPerGap }

  scoreOf at json = do
    exponent <- key "exponent" (within 0 5) at json
    coefficient <- key "coefficient" (atLeast 1) at json
    pure { exponent, coefficient }

  shapeOf at json = do
    id <- key "id" string at json
    name <- key "name" string at json
    drawings <- key "drawings" (array drawing) at json
    pure { id, name, drawings }

  -- 上の段から「/」で区切り、駒の入るマスを「#」、欠けたマスを「.」で書く
  drawing at json = do
    lines <- map String.toCodePointArray <<< split (Pattern "/") <$> string at json
    let
      size = { columns: maybe 0 Array.length (Array.head lines), rows: Array.length lines }
      marked mark = do
        Tuple row line <- Array.mapWithIndex Tuple (Array.reverse lines)
        Tuple column letter <- Array.mapWithIndex Tuple line
        if String.singleton letter == mark then [ { column, row } ] else []
      cells = marked "#"
      missing = marked "."
    check (Array.all (\line -> Array.length line == size.columns) lines) at "どの段も同じ長さにしてください"
    check (Array.length cells + Array.length missing == size.columns * size.rows) at "マスは「#」か「.」で書いてください"
    check (connected cells) at "「#」は、縦か横ですべてつながるようにしてください"
    pure { size, missing }

  boardSize at json = do
    columns <- key "columns" (within 1 20) at json
    rows <- key "rows" (within 1 20) at json
    pure { columns, rows }

-- | 駒の文字を読む。文字を選ぶ一覧に抜けや重なりがないことも確かめる。
parseTiles :: String -> Either ConfigError Tiles
parseTiles = parseFile configPaths.tiles \at json -> do
  tiles <- key "tiles" (array tile) at json
  enlarge <- key "enlarge" letterMap at json
  keyboard <- key "keyboard" (array keyPage) at json
  let
    letters = map _.letter tiles
    keys = Array.filter (_ /= "・") (keyboard >>= _.rows >>= String.toCodePointArray >>> map String.singleton)
  check (Array.length (Array.nub letters) == Array.length letters) (child at "tiles")
    "同じ文字が2回以上あります"
  check (sum (map _.weight tiles) > 0) (child at "tiles")
    "weight が1以上の文字を、少なくとも1つ書いてください"
  check (Array.sort keys == Array.sort letters) (child at "keyboard")
    "tiles の文字を、1回ずつすべて並べてください"
  pure { tiles, enlarge, keyboard }
  where
  keyPage at json = do
    label <- key "label" string at json
    rows <- key "rows" (array string) at json
    pure { label, rows }

  tile at json = do
    letter <- key "letter" oneLetter at json
    weight <- key "weight" (within 0 1000000) at json
    pure { letter, weight }

  letterMap at json = do
    entries <- object at json
    void $ traverse (\from -> oneLetter (child at from) (Json.fromString from)) (Object.keys entries)
    traverseWithIndex (\from -> oneLetter (child at from)) entries

-- | 動きの時間と、駒の大きさを読む。
parseUi :: String -> Either ConfigError Ui
parseUi = parseFile configPaths.ui \at json -> do
  moveMs <- key "moveMs" (atLeast 0) at json
  vanishMs <- key "vanishMs" (atLeast 0) at json
  fallMs <- key "fallMs" (atLeast 0) at json
  shakeMs <- key "shakeMs" (atLeast 0) at json
  tickMs <- key "tickMs" (atLeast 1) at json
  maxTickMs <- key "maxTickMs" (atLeast tickMs) at json
  minTilePx <- key "minTilePx" (atLeast 1) at json
  maxTilePx <- key "maxTilePx" (atLeast minTilePx) at json
  hitRadius <- key "hitRadius" number at json
  check (hitRadius > 0.0 && hitRadius <= 0.5) (child at "hitRadius") "0より大きく0.5以下にしてください"
  tracePointsPerCell <- key "tracePointsPerCell" (atLeast 1) at json
  pure { moveMs, vanishMs, fallMs, shakeMs, tickMs, maxTickMs, minTilePx, maxTilePx, hitRadius, tracePointsPerCell }

-- | 文言を読む。
parseText :: String -> Either ConfigError Text
parseText = parseFile configPaths.text strings

-- | 背景の一覧を読む。先頭が初期値になる。
parseBackgrounds :: String -> Either ConfigError (Array Background)
parseBackgrounds = parseFile configPaths.backgrounds \at json -> do
  backgrounds <- array background at json
  distinct at backgrounds
  pure backgrounds
  where
  background at json = do
    id <- key "id" string at json
    name <- key "name" string at json
    color <- key "color" string at json
    panel <- key "panel" string at json
    ink <- key "ink" string at json
    button <- key "button" string at json
    image <- key "image" (nullable string) at json
    pure { id, name, color, panel, ink, button, image }

-- | 駒の柄の一覧を読む。先頭が初期値になる。
parseDesigns :: String -> Either ConfigError (Array Design)
parseDesigns = parseFile configPaths.designs \at json -> do
  designs <- array design at json
  distinct at designs
  pure designs
  where
  design at json = do
    id <- key "id" string at json
    name <- key "name" string at json
    color <- key "color" string at json
    image <- key "image" string at json
    pure { id, name, color, image }

-- | 盤面の柄の一覧を読む。先頭が初期値になる。
parseSurfaces :: String -> Either ConfigError (Array Surface)
parseSurfaces = parseFile configPaths.surfaces \at json -> do
  surfaces <- array surface at json
  distinct at surfaces
  pure surfaces
  where
  surface at json = do
    id <- key "id" string at json
    name <- key "name" string at json
    color <- key "color" string at json
    line <- key "line" string at json
    rim <- key "rim" string at json
    image <- key "image" string at json
    pure { id, name, color, line, rim, image }

-- | 保存した id で選び直せるよう、id が重ならないことを確かめる。
distinct :: forall r. Location -> Array { id :: String | r } -> Either ConfigError Unit
distinct at options =
  check (Array.length (Array.nub ids) == Array.length ids) at "同じ id が2回以上あります"
  where
  ids = map _.id options

-- | 単語の一覧の場所を読む。
parseDictionaryInfo :: String -> Either ConfigError DictionaryInfo
parseDictionaryInfo = parseFile configPaths.dictionary \at json -> do
  wordList <- key "wordList" string at json
  easyWordList <- key "easyWordList" string at json
  pure { wordList, easyWordList }

-- ------------------------------------------------------- 選んだ設定から決まること

-- | 制限時間がないと終わらないので、補充の無制限は選べない。
allowed :: Settings -> Amount -> Boolean
allowed settings refill = refill /= Unlimited || settings.timeLimitSeconds /= Nothing

-- | 選んだ大きさと形の盤面。
boardShape :: Rules -> Settings -> BoardShape
boardShape rules { board, shape } = fromMaybe { size: board, missing: [] } do
  id <- shape
  { drawings } <- Array.find (\option -> option.id == id) rules.shapes
  Array.find (\drawing -> drawing.size == board) drawings

-- | 手持ちを使わず、好きな文字を選んで置く遊び方か。
freeLetters :: Settings -> Boolean
freeLetters settings = settings.control == Place && settings.refill == Limited 0

-- | 保存してあった設定が、今の選択肢にすべてあるか。
offers :: Rules -> Settings -> Boolean
offers { choices } settings =
  Array.elem settings.control choices.control
    && Array.elem settings.timeLimitSeconds choices.timeLimitSeconds
    && Array.elem settings.refill choices.refill
    && Array.elem settings.board choices.board
    && Array.elem settings.shape choices.shape
    && Array.elem settings.minWordLength choices.minWordLength
    && Array.elem settings.hints choices.hints
    && allowed settings settings.refill

-- | その設定で単語とみなす、最短の長さ。
minWordLength :: Rules -> Settings -> Int
minWordLength rules settings = case settings.control of
  Trace -> settings.minWordLength
  Swap -> rules.modes.swap.minWordLength
  Place -> rules.modes.place.minWordLength

-- | 縦か横にたどって、すべてのマスに行けるか。
connected :: Array Pos -> Boolean
connected cells = not (Array.null cells) && Array.length (spread (Array.take 1 cells)) == Array.length cells
  where
  spread reached =
    let
      next = Array.filter (\cell -> Array.elem cell reached || Array.any (beside cell) reached) cells
    in
      if Array.length next == Array.length reached then reached else spread next
  beside a b = abs (a.column - b.column) + abs (a.row - b.row) == 1

-- | 0以上の整数か "unlimited"。
amount :: Decoder Amount
amount at json
  | toString json == Just "unlimited" = Right Unlimited
  | otherwise = case toNumber json of
      Nothing -> Left (ConfigError at (WrongType "整数か \"unlimited\" "))
      Just _ -> Limited <$> atLeast 0 at json
