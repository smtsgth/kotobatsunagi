-- | 設定ファイル(public/config/ の JSON)を調べて、Core.Config の型に直す。
-- |
-- | 項目が足りないとき、型が違うとき、組み合わせがおかしいときは、ファイル名と項目名つきの
-- | 誤りを返す。足りない値を黙って補うことはしない。
-- | ファイルの読み方はブラウザと Node.js で違うので、読む関数を受け取る(readSources)。
module Core.Config.Parse
  ( module Bundled
  , module Decode
  , parseConfig
  , parseRules
  , parseTiles
  , parseUi
  , readSources
  ) where

import Prelude

import Core.Board (neighbours)
import Core.Bundled (Sources) as Bundled
import Core.Bundled (Sources, files, fill, limits, messages)
import Core.Config (Amount(..), Background, Config, Design, DictionaryInfo, Hand(..), Pos, Rules, Surface, Text, Tiles, Ui, allDirections, allowed, blank, controlName, controlNamed, controls, directionsName, directionsNamed, fits, notOffered, withId)
import Core.Config.Decode (ConfigError(..), Decoder, Problem(..), array, atLeast, boolean, check, child, distinct, key, letters, nullable, number, object, oneLetter, oneOf, parseFile, satisfying, string, strings, within)
import Core.Config.Decode (ConfigError(..), Problem(..), describeError) as Decode
import Core.Display (parseDisplay)
import Core.Sound (parseSound)
import Core.Versus (parseVersus)
import Data.Argonaut.Core (toNumber)
import Data.Argonaut.Core as Json
import Data.Argonaut.Decode (decodeJson)
import Data.Array as Array
import Data.Bifunctor (lmap)
import Data.Either (Either(..), note)
import Data.Foldable (for_, sum)
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.String (Pattern(..), split)
import Data.Traversable (traverse)
import Data.TraversableWithIndex (traverseWithIndex)
import Data.Tuple (Tuple(..))
import Data.Validation.Semigroup (V(..), toEither)
import Foreign.Object as Object

-- | 渡された読み方で、すべての設定ファイルを読む。
readSources :: forall m. Applicative m => (String -> m String) -> m Sources
readSources read =
  { rules: _, tiles: _, ui: _, text: _, dictionary: _, backgrounds: _, designs: _, surfaces: _, sound: _, versus: _, display: _ }
    <$> read files.rules
    <*> read files.tiles
    <*> read files.ui
    <*> read files.text
    <*> read files.dictionary
    <*> read files.backgrounds
    <*> read files.designs
    <*> read files.surfaces
    <*> read files.sound
    <*> read files.versus
    <*> read files.display

-- ---------------------------------------------------------- JSON の検査と変換

-- | すべてのファイルを調べ、誤りはファイルごとに最初の1件を集めて返す。
parseConfig :: Sources -> Either (Array ConfigError) Config
parseConfig sources = toEither $
  { rules: _, tiles: _, ui: _, text: _, dictionary: _, backgrounds: _, designs: _, surfaces: _, sound: _, versus: _, display: _ }
    <$> collect (parseRules sources.rules)
    <*> collect (parseTiles sources.tiles)
    <*> collect (parseUi sources.ui)
    <*> collect (parseText sources.text)
    <*> collect (parseDictionaryInfo sources.dictionary)
    <*> collect (parseBackgrounds sources.backgrounds)
    <*> collect (parseDesigns sources.designs)
    <*> collect (parseSurfaces sources.surfaces)
    <*> collect (parseSound files.sound sources.sound)
    <*> collect (parseVersus files.versus sources.versus)
    <*> collect (parseDisplay files.display sources.display)
  where
  -- V は、途中で止まる Either と違い、すべての誤りをつなげて残す
  collect :: forall a. Either ConfigError a -> V (Array ConfigError) a
  collect = V <<< lmap Array.singleton

-- | 操作、選択肢、盤面の形、得点など、遊びの決まりを読む。
parseRules :: String -> Either ConfigError Rules
parseRules = parseFile files.rules \at json -> do
  maxWordLength <- key "maxWordLength" (atLeast 1) at json
  defaults <- key "defaults" (settings maxWordLength) at json
  choices <- key "choices" (choicesOf maxWordLength) at json
  shapes <- key "shapes" (array shapeOf) at json
  modes <- key "modes" (modesOf maxWordLength) at json
  score <- key "score" scoreOf at json
  allowRepeatedWords <- key "allowRepeatedWords" boolean at json
  recordCount <- key "recordCount" (atLeast 1) at json
  dealAttempts <- key "dealAttempts" (atLeast 1) at json
  countLimit <- key "countLimit" (atLeast 1) at json
  -- 初期値が選択肢になければ、設定の画面で何も選ばれていないように見えてしまう
  for_ (notOffered choices defaults) \name ->
    check false (child (child at "defaults") name) messages.notInChoices
  check (Array.all (\id -> isJust (withId id shapes)) (Array.catMaybes choices.shape))
    (child (child at "choices") "shape")
    messages.unknownShape
  -- 最も小さい盤面に収まる絵があれば、ほかの大きさは引き伸ばして作れる
  let smallest = { columns: choices.board.least, rows: choices.board.least }
  check (Array.all (\{ drawings } -> Array.any (fits smallest) drawings) shapes)
    (child at "shapes")
    messages.missingDrawing
  check (allowed defaults defaults.refill)
    (child (child at "defaults") "refill")
    messages.endless
  pure { defaults, choices, shapes, modes, maxWordLength, score, allowRepeatedWords, recordCount, dealAttempts, countLimit }
  where
  settings maxWordLength at json = do
    control <- key "control" controlOf at json
    timeLimitSeconds <- key "timeLimitSeconds" timeLimit at json
    refill <- key "refill" amount at json
    board <- key "board" boardSize at json
    shape <- key "shape" (nullable string) at json
    shortest <- key "minWordLength" (within 1 maxWordLength) at json
    hints <- key "hints" amount at json
    keep <- key "keep" boolean at json
    shift <- key "shift" boolean at json
    rotate <- key "rotate" boolean at json
    directions <- key "directions" directionsOf at json
    small <- key "small" boolean at json
    place <- key "place" (placeSettings maxWordLength) at json
    pure { control, timeLimitSeconds, refill, board, shape, minWordLength: shortest, hints, keep, shift, rotate, directions, small, place }

  placeSettings maxWordLength at json = do
    shortest <- key "minWordLength" (within 1 maxWordLength) at json
    hand <- key "hand" handOf at json
    filled <- key "filled" (within 0 limits.filledPercent) at json
    pure { minWordLength: shortest, hand, filled }

  choicesOf maxWordLength at json = do
    control <- key "control" (array controlOf) at json
    timeLimitSeconds <- key "timeLimitSeconds" (array timeLimit) at json
    refill <- key "refill" (array amount) at json
    board <- key "board" boardChoices at json
    shape <- key "shape" (array (nullable string)) at json
    shortest <- key "minWordLength" (array (within 1 maxWordLength)) at json
    hints <- key "hints" (array amount) at json
    keep <- key "keep" (array boolean) at json
    shift <- key "shift" (array boolean) at json
    rotate <- key "rotate" (array boolean) at json
    directions <- key "directions" (array directionsOf) at json
    small <- key "small" (array boolean) at json
    place <- key "place" (placeChoices maxWordLength) at json
    pure { control, timeLimitSeconds, refill, board, shape, minWordLength: shortest, hints, keep, shift, rotate, directions, small, place }

  boardChoices at json = do
    least <- key "least" (within 1 limits.boardSide) at json
    most <- key "most" (within least limits.boardSide) at json
    let side = within least most
    presets <- key "presets" (array (sizeOf side)) at json
    pure { least, most, presets }

  placeChoices maxWordLength at json = do
    shortest <- key "minWordLength" (array (within 1 maxWordLength)) at json
    mostHand <- key "mostHand" (atLeast 1) at json
    hands <- key "hands" (array handOf) at json
    filled <- key "filled" filledChoices at json
    pure { minWordLength: shortest, mostHand, hands, filled }

  -- 割合(%)の下限と上限
  filledChoices at json = do
    least <- key "least" (within 0 limits.filledPercent) at json
    most <- key "most" (within least limits.filledPercent) at json
    pure { least, most }

  handOf at json = case decodeJson json of
    Right OneEach -> Right OneEach
    _ -> Drawn <$> atLeast 1 at json

  timeLimit = nullable (atLeast 1)

  controlOf at json = string at json >>= controlNamed >>>
    note (ConfigError at (OutOfRange (oneOf (map controlName controls))))

  directionsOf at json = string at json >>= directionsNamed >>>
    note (ConfigError at (OutOfRange (oneOf (map directionsName allDirections))))

  modesOf maxWordLength at json = do
    trace <- key "trace" (\a j -> { hintLetters: _ } <$> key "hintLetters" (atLeast 1) a j) at json
    swap <- key "swap" (swapOf maxWordLength) at json
    place <- key "place" placeOf at json
    pure { trace, swap, place }

  swapOf maxWordLength at json = do
    shortest <- key "minWordLength" (within 1 maxWordLength) at json
    maxChain <- key "maxChain" (atLeast 1) at json
    redraws <- key "redraws" (atLeast 0) at json
    pure { minWordLength: shortest, maxChain, redraws }

  placeOf at json = do
    lettersPerGap <- key "lettersPerGap" (satisfying (_ > 0.0) messages.positive number) at json
    shiftRatio <- key "shiftRatio" ratio at json
    rotateRatio <- key "rotateRatio" ratio at json
    turnSizes <- key "turnSizes" (array (within 2 limits.boardSide)) at json
    pure { lettersPerGap, shiftRatio, rotateRatio, turnSizes }

  -- マスのうちの割合。すべてのマスにはできない
  ratio = satisfying (\value -> value >= 0.0 && value < 1.0) messages.ratio number

  scoreOf at json = do
    exponent <- key "exponent" (within 0 limits.scoreExponent) at json
    coefficient <- key "coefficient" (atLeast 1) at json
    pure { exponent, coefficient }

  shapeOf at json = do
    id <- key "id" string at json
    name <- key "name" string at json
    drawings <- key "drawings" (array drawing) at json
    pure { id, name, drawings }

  -- 上の段から「/」で区切り、駒の入るマスを「#」、欠けたマスを「.」で書く
  drawing at json = do
    lines <- map letters <<< split (Pattern "/") <$> string at json
    let
      size = { columns: maybe 0 Array.length (Array.head lines), rows: Array.length lines }
      marked mark = do
        Tuple row line <- Array.mapWithIndex Tuple (Array.reverse lines)
        Tuple column letter <- Array.mapWithIndex Tuple line
        if letter == mark then [ { column, row } ] else []
      cells = marked "#"
      missing = marked "."
    check (Array.all (\line -> Array.length line == size.columns) lines) at messages.unevenRows
    check (Array.length cells + Array.length missing == size.columns * size.rows) at messages.unknownMark
    check (connected cells) at messages.disconnected
    pure { size, missing }

  boardSize = sizeOf (within 1 limits.boardSide)

  sizeOf side at json = do
    columns <- key "columns" side at json
    rows <- key "rows" side at json
    pure { columns, rows }

-- | 駒の文字を読む。文字を選ぶ一覧に抜けや重なりがないことも確かめる。
parseTiles :: String -> Either ConfigError Tiles
parseTiles = parseFile files.tiles \at json -> do
  weights <- key "tiles" (array tile) at json
  small <- key "small" letterMap at json
  enlarge <- key "enlarge" letterMap at json
  keyboard <- key "keyboard" (array keyPage) at json
  let
    tiles = map (\{ letter, weight } -> { letter, weight }) weights
    plain = Array.mapMaybe (\one -> if Object.member one.letter small then Nothing else Just { letter: one.letter, weight: one.plain }) weights
    listed = map _.letter tiles
    keys = Array.filter (_ /= blank) (keyboard >>= _.rows >>= letters)
  check (Array.length (Array.nub listed) == Array.length listed) (child at "tiles")
    messages.repeatedLetter
  check (sum (map _.weight tiles) > 0 && sum (map _.weight plain) > 0) (child at "tiles")
    messages.noWeight
  check (Array.sort keys == Array.sort listed) (child at "keyboard")
    messages.wrongKeyboard
  pure { tiles, plain, small, enlarge, keyboard }
  where
  keyPage at json = do
    label <- key "label" string at json
    rows <- key "rows" (array string) at json
    pure { label, rows }

  tile at json = do
    letter <- key "letter" oneLetter at json
    weight <- key "weight" (within 0 limits.tileWeight) at json
    plain <- key "plain" (within 0 limits.tileWeight) at json
    pure { letter, weight, plain }

  letterMap at json = do
    entries <- object at json
    void $ traverse (\from -> oneLetter (child at from) (Json.fromString from)) (Object.keys entries)
    traverseWithIndex (\from -> oneLetter (child at from)) entries

-- | 動きの時間と、駒の大きさを読む。
parseUi :: String -> Either ConfigError Ui
parseUi = parseFile files.ui \at json -> do
  moveMs <- key "moveMs" (atLeast 0) at json
  vanishMs <- key "vanishMs" (atLeast 0) at json
  fallMs <- key "fallMs" (atLeast 0) at json
  shakeMs <- key "shakeMs" (atLeast 0) at json
  turnMs <- key "turnMs" (atLeast 1) at json
  tickMs <- key "tickMs" (atLeast 1) at json
  maxTickMs <- key "maxTickMs" (atLeast tickMs) at json
  minTilePx <- key "minTilePx" (atLeast 1) at json
  maxTilePx <- key "maxTilePx" (atLeast minTilePx) at json
  zoomMinTilePx <- key "zoomMinTilePx" (within 1 minTilePx) at json
  zoomMaxTilePx <- key "zoomMaxTilePx" (atLeast maxTilePx) at json
  zoomStep <- key "zoomStep" (satisfying (_ > 1.0) messages.aboveOne number) at json
  zoomWheelPx <- key "zoomWheelPx" (atLeast 1) at json
  hitRadius <- key "hitRadius" (satisfying (\radius -> radius > 0.0 && radius <= limits.hitRadius) (fill messages.radius [ Tuple "high" (show limits.hitRadius) ]) number) at json
  tracePointsPerCell <- key "tracePointsPerCell" (atLeast 1) at json
  handColumns <- key "handColumns" (atLeast 1) at json
  handRows <- key "handRows" (atLeast 1) at json
  spareCells <- key "spareCells" (atLeast 0) at json
  panRatio <- key "panRatio" (satisfying (_ > 0.0) messages.positive number) at json
  firstCells <- key "firstCells" (atLeast 1) at json
  panMs <- key "panMs" (atLeast 0) at json
  designShift <- key "designShift" (atLeast 0) at json
  designSamples <- key "designSamples" (atLeast 1) at json
  briefRows <- key "briefRows" (atLeast 1) at json
  briefLeastPx <- key "briefLeastPx" (atLeast 1) at json
  pure
    { moveMs, vanishMs, fallMs, shakeMs, turnMs, tickMs, maxTickMs, minTilePx, maxTilePx, zoomMinTilePx, zoomMaxTilePx, zoomStep, zoomWheelPx, hitRadius, tracePointsPerCell, handColumns, handRows, spareCells, firstCells, panRatio, panMs, designShift, designSamples, briefRows, briefLeastPx }

-- | 文言を読む。
parseText :: String -> Either ConfigError Text
parseText = parseFile files.text strings

-- | 選択肢の一覧だけでできたファイルを読む。先頭が初期値になる。
parseOptions :: forall r. String -> Decoder { id :: String | r } -> String -> Either ConfigError (Array { id :: String | r })
parseOptions file option = parseFile file \at json -> do
  options <- array option at json
  distinct at options
  pure options

-- | 背景の一覧を読む。
parseBackgrounds :: String -> Either ConfigError (Array Background)
parseBackgrounds = parseOptions files.backgrounds \at json -> do
  id <- key "id" string at json
  name <- key "name" string at json
  color <- key "color" string at json
  panel <- key "panel" string at json
  ink <- key "ink" string at json
  button <- key "button" string at json
  image <- key "image" (nullable string) at json
  pure { id, name, color, panel, ink, button, image }

-- | 盤面の柄の一覧を読む。
parseSurfaces :: String -> Either ConfigError (Array Surface)
parseSurfaces = parseOptions files.surfaces strings

-- | 駒の柄の一覧を読む。
parseDesigns :: String -> Either ConfigError (Array Design)
parseDesigns = parseOptions files.designs strings

-- | 単語の一覧の場所を読む。
parseDictionaryInfo :: String -> Either ConfigError DictionaryInfo
parseDictionaryInfo = parseFile files.dictionary \at json -> do
  wordList <- key "wordList" string at json
  easyWordList <- key "easyWordList" string at json
  meaningList <- key "meaningList" string at json
  joyoList <- key "joyoList" string at json
  rubyList <- key "rubyList" string at json
  meaningSources <- key "meaningSources" (array strings) at json
  pure { wordList, easyWordList, meaningList, joyoList, rubyList, meaningSources }

-- | 縦か横にたどって、すべてのマスに行けるか。
connected :: Array Pos -> Boolean
connected cells = not (Array.null cells) && Array.length (spread (Array.take 1 cells)) == Array.length cells
  where
  spread reached =
    let
      next = Array.filter (\cell -> Array.elem cell reached || Array.any (neighbours cell) reached) cells
    in
      if Array.length next == Array.length reached then reached else spread next

-- | 0以上の整数か "unlimited"。
amount :: Decoder Amount
amount at json = case decodeJson json, toNumber json of
  Right Unlimited, _ -> Right Unlimited
  _, Just _ -> Limited <$> atLeast 0 at json
  _, Nothing -> Left (ConfigError at (WrongType messages.amount))
