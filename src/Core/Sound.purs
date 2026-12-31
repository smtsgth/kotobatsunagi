-- | sound.json を読む。楽器、効果音、曲の設定と、譜面を音の一覧に直す処理。
-- |
-- | ここでは「いつ、どの高さで、どの楽器を鳴らすか」までを計算する。
-- | 波形を作るのは UI/Synth.js、鳴らすのは UI/Browser.js。
-- | 譜面の書き方は README の「音」にある。
module Core.Sound
  ( Effects
  , Instrument
  , Note
  , Playback
  , Score
  , Sound
  , Tune
  , parseSound
  ) where

import Prelude

import Core.Bundled (fill, limits, messages)
import Core.Config.Decode (ConfigError(..), Decoder, Problem(..), array, atLeast, check, child, distinct, key, number, object, oneOf, parseFile, satisfying, string, within)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl, maximum)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number (fromString, pow, round)
import Data.Ord (abs)
import Data.String (Pattern(..), split)
import Data.String.CodeUnits (charAt, drop, take)
import Data.Traversable (traverse)
import Data.TraversableWithIndex (traverseWithIndex)
import Data.Tuple (Tuple(..))
import Foreign.Object (Object)
import Foreign.Object as Object

-- | params の意味は、音を作る UI/Synth.js の kind ごとに違う。
type Instrument = { id :: String, kind :: String, gain :: Number, params :: Object Number }

-- | at と seconds は秒、hertz は音の高さ。
type Note = { at :: Number, seconds :: Number, hertz :: Number, instrument :: Instrument }

-- | 時刻の順に並べた音と、全体の長さ(秒)。
type Score = { notes :: Array Note, seconds :: Number }

-- | 効果音。鳴らす場面ごとに1つ。
-- | start は開始、place は駒を動かしたとき、made は単語ができたとき、rejected は作れなかったとき、
-- | hint はヒント、over は終わり。
type Effects =
  { start :: Score
  , place :: Score
  , made :: Score
  , rejected :: Score
  , hint :: Score
  , over :: Score
  }

-- | repeat は、順に流すときに続けて繰り返す回数。
type Tune = { id :: String, name :: String, repeat :: Int, score :: Score }

-- | 曲の流し方。単位は秒。
-- |
-- | - aheadSeconds: どこまで先の音を予約しておくか。checkSeconds より十分に長くする
-- | - checkSeconds: 予約を足す間隔
-- | - startSeconds: 曲を選んでから鳴り始めるまで
-- | - changeSeconds: 音量を変えるときの滑らかさ
-- | - fadeSeconds: 止めるときの消え方。この時間ごとに約 1/3 になる
-- | - fadeTimes: fadeSeconds の何回分たったら、聞こえなくなったとみなして片付けるか
-- | - leadSeconds: 効果音を鳴らすまでの間。波形の計算で少し遅れても、和音がそろうようにする
type Playback =
  { aheadSeconds :: Number
  , checkSeconds :: Number
  , startSeconds :: Number
  , changeSeconds :: Number
  , fadeSeconds :: Number
  , fadeTimes :: Number
  , leadSeconds :: Number
  }

-- | musicVolume と effectVolume は、音量をいちばん上の段(volumeSteps)にしたときの大きさ。
type Sound =
  { playback :: Playback
  , volumeSteps :: Int
  , musicVolume :: Number
  , musicStep :: Int
  , effectVolume :: Number
  , effectStep :: Int
  , effects :: Effects
  , tunes :: Array Tune
  }

-- | file は、誤りの説明に出すファイル名。
parseSound :: String -> String -> Either ConfigError Sound
parseSound file = parseFile file \at json -> do
  volumeSteps <- key "volumeSteps" (within 1 100) at json
  musicVolume <- key "musicVolume" volume at json
  musicStep <- key "musicStep" (within 0 volumeSteps) at json
  effectVolume <- key "effectVolume" volume at json
  effectStep <- key "effectStep" (within 0 volumeSteps) at json
  playback <- key "playback" playbackOf at json
  tuning <- key "tuningHz" positive at json
  instruments <- key "instruments" (\a j -> object a j >>= traverseWithIndex (\id -> instrument id (child a id))) at json
  effects <- key "effects" (effectsOf (scoreOf tuning instruments)) at json
  tunes <- key "tunes" (array (tune (scoreOf tuning instruments))) at json
  distinct (child at "tunes") tunes
  pure { playback, volumeSteps, musicVolume, musicStep, effectVolume, effectStep, effects, tunes }
  where
  volume = satisfying (between 0.0 1.0) messages.volume number
  positive = satisfying (_ > 0.0) messages.positive number

  playbackOf at json = do
    aheadSeconds <- key "aheadSeconds" positive at json
    checkSeconds <- key "checkSeconds" positive at json
    startSeconds <- key "startSeconds" positive at json
    changeSeconds <- key "changeSeconds" positive at json
    fadeSeconds <- key "fadeSeconds" positive at json
    fadeTimes <- key "fadeTimes" positive at json
    leadSeconds <- key "leadSeconds" positive at json
    check (aheadSeconds > checkSeconds) (child at "aheadSeconds") messages.tooShortAhead
    pure { aheadSeconds, checkSeconds, startSeconds, changeSeconds, fadeSeconds, fadeTimes, leadSeconds }

  effectsOf score at json = do
    start <- key "start" score at json
    place <- key "place" score at json
    made <- key "made" score at json
    rejected <- key "rejected" score at json
    hint <- key "hint" score at json
    over <- key "over" score at json
    pure { start, place, made, rejected, hint, over }

  tune score at json = do
    id <- key "id" string at json
    name <- key "name" string at json
    times <- key "repeat" (atLeast 1) at json
    parsed <- score at json
    pure { id, name, repeat: times, score: parsed }

-- | 楽器を1つ読む。kind ごとに決まった数値が、すべてそろっていることを確かめる。
instrument :: String -> Decoder Instrument
instrument id at json = do
  kind <- key "kind" string at json
  gain <- key "gain" number at json
  names <- case Object.lookup kind needed of
    Just names -> Right names
    Nothing -> Left (ConfigError (child at "kind") (OutOfRange (oneOf (Object.keys needed))))
  params <- key "params" (\a j -> Object.fromFoldable <$> traverse (\name -> Tuple name <$> key name number a j) names) at json
  pure { id, kind, gain, params }
  where
  needed = Object.fromHomogeneous
    { string: [ "decay", "brightness", "pluck", "drive", "driveScale", "release", "seed" ]
    , wind: [ "attack", "release", "breath", "overtone", "thirdOvertone", "vibrato", "vibratoHz", "vibratoDelay", "vibratoRise", "scoop", "scoopTime", "puff", "puffTime", "airSmoothing", "toneLevel", "level", "seed" ]
    , drum: [ "decay", "decayRate", "bend", "bendTime", "click", "clickTime", "release", "seed" ]
    , struck: [ "decay", "partials", "stretch", "decayRate", "click", "clickTime", "release", "seed" ]
    }

-- | 1つの曲か効果音を読み、すべてのパートの音を時刻の順に混ぜる。
-- | 短いパートは、最も長いパートの終わりまで繰り返す。
scoreOf :: Number -> Object Instrument -> Decoder Score
scoreOf tuning instruments at json = do
  tempo <- key "tempo" (atLeast 1) at json
  parts <- key "parts" (array part) at json
  let
    beats = fromMaybe 0.0 (maximum (map _.beats parts))
    -- 1拍の秒数。tempo は1分間の拍の数
    beat = 60.0 / Int.toNumber tempo
    fits one = let times = beats / one.beats in abs (times - round times) < limits.loopError
    sounding one = do
      times <- Array.range 0 (Int.round (beats / one.beats) - 1)
      note <- one.notes
      pure
        { at: (Int.toNumber times * one.beats + note.at) * beat
        , seconds: note.beats * beat
        , hertz: note.hertz
        , instrument: one.instrument
        }
  check (Array.all (\one -> one.beats > 0.0 && fits one) parts) (child at "parts")
    messages.unevenParts
  pure { notes: Array.sortWith _.at (parts >>= sounding), seconds: beats * beat }
  where
  part partAt partJson = do
    id <- key "instrument" string partAt partJson
    found <- maybe (Left (ConfigError (child partAt "instrument") (OutOfRange messages.unknownInstrument))) Right
      (Object.lookup id instruments)
    source <- key "notes" string partAt partJson
    case readNotes tuning source of
      Left token -> Left (ConfigError (child partAt "notes") (OutOfRange (fill messages.unreadableNote [ Tuple "note" token ])))
      Right { notes, beats } -> Right { instrument: found, notes, beats }

-- | 譜面に書いてあるままの音。単位は拍。
type Written = { at :: Number, beats :: Number, hertz :: Number }

-- | 「A4:2」は A4 を2拍、「A4+E5」は和音、「-」は休み。長さを省くと1拍。「|」は区切りで、意味はない。
-- | 読めなければ、その部分を返す。
readNotes :: Number -> String -> Either String { notes :: Array Written, beats :: Number }
readNotes tuning source = foldl step (Right { notes: [], beats: 0.0 }) tokens
  where
  tokens = Array.filter (\token -> token /= "" && token /= "|") (split (Pattern " ") source)

  step before token = do
    { notes, beats } <- before
    Tuple names length <- case split (Pattern ":") token of
      [ names ] -> Right (Tuple names 1.0)
      [ names, written ] -> case fromString written of
        Just length | length > 0.0 -> Right (Tuple names length)
        _ -> Left token
      _ -> Left token
    pitches <- if names == "-" then Right [] else maybe (Left token) Right (traverse (pitch tuning) (split (Pattern "+") names))
    pure { notes: notes <> map { at: beats, beats: length, hertz: _ } pitches, beats: beats + length }

-- | 「C#4」「Eb5」のような音名を、A4 を tuning(Hz)とした平均律の高さに直す。
-- | 半音上がるごとに2の12乗根を掛け、12回で1オクターブ(2倍)になる。
pitch :: Number -> String -> Maybe Number
pitch tuning name = do
  base <- Object.lookup (take 1 name) steps
  let
    shift = case charAt 1 name of
      Just '#' -> 1
      Just 'b' -> -1
      _ -> 0
  octave <- Int.fromString (drop (if shift == 0 then 1 else 2) name)
  -- C4 から数えた半音の数から、A4 までの9を引く
  pure (tuning * pow 2.0 (Int.toNumber (base + shift + 12 * (octave - 4) - 9) / 12.0))
  where
  -- C から数えた半音の数
  steps = Object.fromHomogeneous { "C": 0, "D": 2, "E": 4, "F": 5, "G": 7, "A": 9, "B": 11 }
