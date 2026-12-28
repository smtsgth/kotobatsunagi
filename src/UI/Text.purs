-- | 設定ファイルの文言(text.json)と値から、画面に出す文を作る。
-- | 言葉そのものは text.json にあり、ここには組み立て方だけを書く。
module UI.Text
  ( Cell
  , boardText
  , controlText
  , clockText
  , counted
  , entryText
  , explanation
  , figure
  , foundText
  , handText
  , hintsText
  , directionsText
  , keepText
  , minWordLengthText
  , openingText
  , refillText
  , rejectionText
  , shapeText
  , summary
  , timeLimitText
  ) where

import Prelude

import Core.Bundled (fill)
import Core.Config (Amount(..), BoardSize, Control(..), Directions(..), Hand(..), Rules, Settings, Text, blank, freeLetters, letters, minWordLength, withId)
import Core.Meanings (Glossary(..), lookup)
import Core.Records (Entry)
import Core.State (Hint, Rejection(..), Setup)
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

controlText :: Text -> Control -> String
controlText text = case _ of
  Trace -> text.controlTrace
  Swap -> text.controlSwap
  Place -> text.controlPlace

refillText :: Text -> Amount -> String
refillText text = case _ of
  Limited 0 -> text.refillNone
  Limited count -> counted text.refillCount count
  Unlimited -> text.refillUnlimitedChoice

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

boardText :: Text -> BoardSize -> String
boardText text { columns, rows } =
  fill text.boardSize [ Tuple "columns" (show columns), Tuple "rows" (show rows) ]

-- | 盤面の形の名前。Nothing は長方形。
shapeText :: Text -> Rules -> Maybe String -> String
shapeText text rules shape = maybe text.shapeRectangle _.name (shape >>= (withId <@> rules.shapes))

minWordLengthText :: Text -> Int -> String
minWordLengthText text count = counted text.minWordLengthCount count

timeLimitText :: Text -> Maybe Int -> String
timeLimitText text = case _ of
  Nothing -> text.timeLimitNone
  Just seconds
    | seconds `mod` 60 == 0 -> fill text.timeLimitMinutes [ Tuple "minutes" (show (seconds / 60)) ]
    | otherwise -> fill text.timeLimitSeconds [ Tuple "seconds" (show seconds) ]

hintsText :: Text -> Amount -> String
hintsText text = case _ of
  Limited 0 -> text.hintsNone
  Limited count -> counted text.hintsCount count
  Unlimited -> text.hintsUnlimited

-- | 残り時間。0秒と出ている間に遊べないよう、端数は切り上げる。
clockText :: Text -> Int -> String
clockText text leftMs = fill text.timeLeft [ Tuple "minutes" (show (seconds / 60)), Tuple "seconds" (padded (seconds `mod` 60)) ]
  where
  seconds = (leftMs + 999) / 1000
  padded n = if n < 10 then "0" <> show n else show n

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
      [] -> [ fill text.meaningFormsOnly [ Tuple "forms" (joinWith "、" (map _.form entries)) ] ]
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
