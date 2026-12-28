-- | 設定ファイルの文言(text.json)と値から、画面に出す文を作る。
-- | 言葉そのものは text.json にあり、ここには組み立て方だけを書く。
module UI.Text
  ( Cell
  , boardText
  , controlText
  , clockText
  , counted
  , dateText
  , entryText
  , explanation
  , figure
  , foundText
  , handText
  , hintsText
  , directionsText
  , keepText
  , madeText
  , minWordLengthText
  , nameText
  , newsText
  , openingText
  , refillText
  , rejectionText
  , scoreText
  , shapeText
  , summary
  , timeLimitText
  , turnLeftText
  ) where

import Prelude

import Core.Bundled (fill)
import Core.Config (Amount(..), BoardSize, Control(..), Directions(..), Hand(..), Rules, Settings, Text, blank, freeLetters, letters, minWordLength, withId)
import Core.Meanings (Glossary(..), lookup)
import Core.Records (Entry)
import Core.State (Hint, Rejection(..), Setup, WordMade)
import Core.Words (PathProblem(..))
import Data.Array as Array
import Data.Foldable (foldl, sum)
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

-- | 「隣と入替え」と置く操作で、単語を読む向き。
directionsText :: Text -> Directions -> String
directionsText text = case _ of
  Straight -> text.directionsStraight
  Diagonal -> text.directionsDiagonal
  AllWays -> text.directionsAll

-- | 置く操作で、始めに持つ駒。
handText :: Text -> Hand -> String
handText text = case _ of
  Drawn count -> counted text.handCount count
  OneEach -> text.handOneEach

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

-- | 単語の意味。同じ読みの語が複数あれば、1つに1行ずつ返す。
explanation :: Text -> Glossary -> String -> Array String
explanation text glossary word = case glossary of
  Loading -> [ text.meaningLoading ]
  Unavailable -> [ text.meaningFailed ]
  Ready meanings -> case lookup meanings word of
    [] -> [ fill text.meaningNone [ Tuple "word" word ] ]
    entries -> case Array.mapMaybe explained entries of
      [] -> [ fill text.meaningFormsOnly [ Tuple "forms" (joinWith text.separator (map _.form entries)) ] ]
      known -> known
  where
  explained { form, meaning } = meaning <#> \words -> fill text.meaning [ Tuple "form" form, Tuple "meaning" words ]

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
  ] <> (if settings.control == Trace then [] else [ text.directions <> " " <> directionsText text settings.directions ])
    <> (if settings.keep then [ text.keep <> " " <> keepText text true ] else [])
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

-- | 一度にできた単語と得点。listed 語までは並べ、それより多ければ newsText でまとめる。
madeText :: Text -> Int -> Array WordMade -> String
madeText text listed made
  | Array.length made > listed = newsText text made
  | otherwise = joinWith " " (map (wordText text) made)

-- | 1手で作った単語のまとめ。2語以上なら、最初の単語と合計だけにして1行に収める。なければ空。
newsText :: Text -> Array WordMade -> String
newsText text made = case made of
  [] -> ""
  [ one ] -> wordText text one
  _ -> fill text.madeMany
    [ Tuple "word" (maybe "" _.word (Array.head made))
    , Tuple "count" (show (Array.length made))
    , Tuple "points" (show (sum (map _.points made)))
    ]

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
