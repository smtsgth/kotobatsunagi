-- | 設定ファイルの文言(text.json)と値から、画面に出す文を作る。
-- | 言葉そのものは text.json にあり、ここには組み立て方だけを書く。
module UI.Text
  ( Cell
  , Line
  , boardText
  , controlText
  , clockText
  , counted
  , dateText
  , entryText
  , explanation
  , figure
  , filledText
  , foundText
  , handText
  , hintsText
  , directionsText
  , keepText
  , lineText
  , rotateText
  , shiftText
  , minWordLengthText
  , nameText
  , placeText
  , rowsText
  , secondsText
  , openingText
  , refillText
  , rejectionText
  , scoreText
  , shapeText
  , smallText
  , summary
  , timeLimitText
  , turnLeftText
  , wordText
  ) where

import Prelude

import Core.Bundled (fill)
import Core.Config (Amount(..), BoardSize, Control(..), Directions(..), Hand(..), Rules, Settings, Text, blank, freeLetters, letters, minWordLength, withId)
import Core.Display (Place(..), tenths)
import Core.Meanings (Glossary(..), lookup)
import Core.Records (Entry)
import Core.State (Hint, Rejection(..), Setup, WordMade)
import Core.Words (PathProblem(..))
import Data.Array as Array
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (Pattern(..), joinWith, split)
import Data.Tuple (Tuple(..))

-- | 文言の {count} を数に置き換える。
counted :: String -> Int -> String
counted text count = fill text [ Tuple "count" (show count) ]

-- 以下は、ルールの設定の値を言葉にする。設定の画面とルールの要約の両方で使う

-- | 操作の名前。
controlText :: Text -> Control -> String
controlText text = case _ of
  Trace -> text.controlTrace
  Swap -> text.controlSwap
  Place -> text.controlPlace

-- | 補充の数。0 は「なし」になる。
refillText :: Text -> Amount -> String
refillText text = case _ of
  Limited 0 -> text.refillNone
  Limited count -> counted text.refillCount count
  Unlimited -> text.refillUnlimitedChoice

-- | 単語になった駒が、残るか消えるか。
keepText :: Text -> Boolean -> String
keepText text keep = if keep then text.keepOn else text.keepOff

-- | 回すマスの有り無し。
rotateText :: Text -> Boolean -> String
rotateText text rotate = if rotate then text.rotateOn else text.rotateOff

-- | ずらすマスの有り無し。
shiftText :: Text -> Boolean -> String
shiftText text shift = if shift then text.shiftOn else text.shiftOff

-- | 「隣と入替え」と置く操作で、単語を読む向き。
directionsText :: Text -> Directions -> String
directionsText text = case _ of
  Straight -> text.directionsStraight
  Diagonal -> text.directionsDiagonal
  AllWays -> text.directionsAll

-- | 小さい「っゃゅょ」の駒を使うか。
smallText :: Text -> Boolean -> String
smallText text small = if small then text.smallOn else text.smallOff

-- | 置く操作で、始めに持つ駒。
handText :: Text -> Hand -> String
handText text = case _ of
  Drawn count -> counted text.handCount count
  OneEach -> text.handOneEach

-- | 置く操作で、始めに置いてある駒の割合。
filledText :: Text -> Int -> String
filledText text percent = fill text.filledPercent [ Tuple "percent" (show percent) ]

-- | 盤面の大きさ。
boardText :: Text -> BoardSize -> String
boardText text { columns, rows } =
  fill text.boardSize [ Tuple "columns" (show columns), Tuple "rows" (show rows) ]

-- | 盤面の形の名前。Nothing は長方形。
shapeText :: Text -> Rules -> Maybe String -> String
shapeText text rules shape = maybe text.shapeRectangle _.name (shape >>= (withId <@> rules.shapes))

-- | 単語とみなす最短の長さ。
minWordLengthText :: Text -> Int -> String
minWordLengthText text count = counted text.minWordLengthCount count

-- | 制限時間。ちょうど割り切れるときは分で、そうでなければ秒で書く。対戦の1手の時間にも使う。
timeLimitText :: Text -> Maybe Int -> String
timeLimitText text = case _ of
  Nothing -> text.timeLimitNone
  Just seconds
    | seconds `mod` 60 == 0 -> fill text.timeLimitMinutes [ Tuple "minutes" (show (seconds / 60)) ]
    | otherwise -> fill text.timeLimitSeconds [ Tuple "seconds" (show seconds) ]

-- | ヒントを使える回数。
hintsText :: Text -> Amount -> String
hintsText text = case _ of
  Limited 0 -> text.hintsNone
  Limited count -> counted text.hintsCount count
  Unlimited -> text.hintsUnlimited

-- 以下は、「設定」で選ぶ、表示の出し方を言葉にする

-- | 表示を置く所。
placeText :: Text -> Place -> String
placeText text = case _ of
  Auto -> text.placeAuto
  Header -> text.placeHeader
  Top -> text.placeTop
  Above -> text.placeAbove
  Below -> text.placeBelow
  Bottom -> text.placeBottom

-- | 表示の行の数。
rowsText :: Text -> Maybe Int -> String
rowsText text = maybe text.rowsAuto (counted text.rowsCount)

-- | 表示しておく時間。0.1秒の位まで書く。
secondsText :: Text -> Number -> String
secondsText text seconds = fill text.secondsCount [ Tuple "count" (show (count / 10) <> "." <> show (count `mod` 10)) ]
  where
  count = tenths seconds

-- | 得点。
scoreText :: Text -> Int -> String
scoreText text points = fill text.score [ Tuple "points" (show points) ]

-- | ミリ秒を秒に直す。0秒と出ている間に遊べないよう、端数は切り上げる。
secondsLeft :: Int -> Int
secondsLeft leftMs = (leftMs + 999) / 1000

-- | この1手の残り時間。
turnLeftText :: Text -> Int -> String
turnLeftText text leftMs = fill text.turnLeft [ Tuple "seconds" (show (secondsLeft leftMs)) ]

-- | 残り時間。秒はいつも2桁で書く。
clockText :: Text -> Int -> String
clockText text leftMs = fill text.timeLeft [ Tuple "minutes" (show (seconds / 60)), Tuple "seconds" (padded (seconds `mod` 60)) ]
  where
  seconds = secondsLeft leftMs
  padded n = if n < 10 then "0" <> show n else show n

-- | 記録に残す日付。month は 1 から数える。
dateText :: Text -> { year :: Int, month :: Int, day :: Int } -> String
dateText text { year, month, day } =
  fill text.date [ Tuple "year" (show year), Tuple "month" (show month), Tuple "day" (show day) ]

-- | 記録の1行。
entryText :: Text -> Entry -> String
entryText text entry = fill text.recordLine
  [ Tuple "points" (show entry.score)
  , Tuple "words" (show entry.words)
  , Tuple "longest" entry.longest
  , Tuple "date" entry.date
  ]

-- | 単語の意味の1つ。説明の前(書き方)と後(出典)は、説明を短くするときも残すので、分けて持つ。
type Line = { head :: String, body :: String, tail :: String }

-- | 意味の1つを、つなげた文にする。
lineText :: Line -> String
lineText { head, body, tail } = head <> body <> tail

-- | 単語の意味。同じ読みの語が複数あれば、1つに1行ずつ返す。
explanation :: Text -> Glossary -> String -> Array Line
explanation text glossary word = case glossary of
  Loading -> [ only text.meaningLoading ]
  Unavailable -> [ only text.meaningFailed ]
  Ready meanings -> case lookup meanings word of
    [] -> [ only (fill text.meaningNone [ Tuple "word" word ]) ]
    entries -> case Array.mapMaybe explained entries of
      [] -> [ only (fill text.meaningFormsOnly [ Tuple "forms" (joinWith text.separator (map _.form entries)) ]) ]
      known -> known
  where
  -- 引用した意味には、出典の名前を添える
  explained { form, meaning, source } = meaning <#> \words -> case source of
    Nothing -> around words text.meaning [ Tuple "form" form ]
    Just name -> around words text.meaningQuoted [ Tuple "form" form, Tuple "source" name ]
  only body = { head: "", body, tail: "" }
  -- 文言を {meaning} の前と後に分ける
  around body template values = case split (Pattern "{meaning}") template of
    [ head, tail ] -> { head: fill head values, body, tail: fill tail values }
    _ -> only (fill template (Array.snoc values (Tuple "meaning" body)))

-- | 遊び方の図の1マス。letter が Nothing なら空き、marked は光っている駒。
type Cell = { letter :: Maybe String, marked :: Boolean }

-- | 遊び方の図。「/」で段を分け、「*」は直前の駒を光らせ、「・」は空きにする。
figure :: String -> Array (Array Cell)
figure source = foldl cell [] <<< letters <$> split (Pattern "/") source
  where
  cell row letter
    | letter == "*" = fromMaybe row (Array.modifyAt (Array.length row - 1) _ { marked = true } row)
    | letter == blank = Array.snoc row { letter: Nothing, marked: false }
    | otherwise = Array.snoc row { letter: Just letter, marked: false }

-- | ルールの要点を1行にする。
summary :: Text -> Rules -> Settings -> String
summary text rules settings = joinWith " / " $
  [ controlText text settings.control
  , text.board <> " " <> boardText text settings.board <> " " <> shapeText text rules settings.shape
  , text.refill <> " " <> refillText text settings.refill
  , text.timeLimit <> " " <> timeLimitText text settings.timeLimitSeconds
  , text.hints <> " " <> hintsText text settings.hints
  , text.minWordLength <> " " <> minWordLengthText text (minWordLength rules settings)
  , text.small <> " " <> smallText text settings.small
  ] <> (if settings.control == Trace then [] else [ text.directions <> " " <> directionsText text settings.directions ])
    <> (if settings.keep then [ text.keep <> " " <> keepText text true ] else [])
    <> (if settings.control == Place && settings.shift then [ text.shift <> " " <> shiftText text true ] else [])
    <> (if settings.control == Place && settings.rotate then [ text.rotate <> " " <> rotateText text true ] else [])
    <> (if settings.control == Place then [ text.filled <> " " <> filledText text settings.place.filled ] else [])
    <> if settings.control == Place && not (freeLetters settings) then [ text.hand <> " " <> handText text settings.place.hand ] else []

-- | 始めたときに出す、操作のひとこと。
openingText :: Text -> Settings -> String
openingText text settings = case settings.control of
  Trace -> text.hintTrace
  Swap -> text.hintSwap
  Place -> if freeLetters settings then text.hintWrite else text.hintPlace

-- | ヒントを出したときのひとこと。
foundText :: Text -> Settings -> Hint -> String
foundText text settings { letter } = case settings.control of
  Trace -> text.hintFound
  Swap -> text.hintSwapFound
  Place -> maybe text.hintPlaceFound (\one -> fill text.hintWriteFound [ Tuple "letter" one ]) letter

-- | 作った単語1つと、その得点。
wordText :: Text -> WordMade -> String
wordText text { word, points } = fill text.made [ Tuple "word" word, Tuple "points" (show points) ]

-- | 対戦で、番の人の名前を入れた文。
nameText :: String -> String -> String
nameText template name = fill template [ Tuple "name" name ]

-- | 手を受け付けなかった理由。
rejectionText :: Text -> Setup -> Rejection -> String
rejectionText text setup = case _ of
  NotInDictionary word -> fill text.notInDictionary [ Tuple "word" word ]
  AlreadyUsed word -> fill text.alreadyUsed [ Tuple "word" word ]
  InvalidPath TooShort -> counted text.tooShort (minWordLength setup.rules setup.settings)
  InvalidPath TooLong -> counted text.tooLong setup.rules.maxWordLength
  InvalidPath _ -> text.invalidPath
  NotNeighbours -> text.notNeighbours
  NoWord -> text.noWord
  CannotPlace -> text.occupied
