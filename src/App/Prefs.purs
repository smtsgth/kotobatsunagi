-- | 「設定」の画面で選んだ値と、そこから決まること(音量、流す曲、使う柄)。
module App.Prefs
  ( Prefs
  , brief
  , chosen
  , designMixed
  , display
  , effectStep
  , effectVolume
  , fresh
  , musicOff
  , musicStep
  , musicVolume
  , playlist
  ) where

import Prelude

import Control.Alt ((<|>))
import Core.Config (Control, Settings, withId)
import Core.Display (Display, DisplayInfo, usable)
import Core.Sound (Sound, Tune)
import Core.Versus (Versus)
import Data.Array as Array
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)

-- | 端末に保存する形。項目の名前や型を変えると、それまでの保存は読めなくなる。
-- | 項目を足すときは Maybe にすると、項目がない古い保存も読める。
type Prefs =
  -- | 最後に選んだルールの設定
  { settings :: Maybe Settings
  -- | 効果音を鳴らすか
  , sound :: Boolean
  -- | 効果音の音量の段。Nothing は sound.json の初期値
  , soundStep :: Maybe Int
  -- | 曲の id か musicOff。Nothing は、すべての曲を順に流す
  , music :: Maybe String
  -- | 音楽の音量の段。Nothing は sound.json の初期値
  , musicStep :: Maybe Int
  -- | 遊び方を見たことのある操作
  , seenHowTo :: Array Control
  -- | 背景の id。Nothing は一覧の先頭
  , background :: Maybe String
  -- | 盤面の柄の id。Nothing は一覧の先頭
  , surface :: Maybe String
  -- | 駒の柄の id か designMixed。Nothing は一覧の先頭
  , design :: Maybe String
  -- | 対戦の設定。Nothing は versus.json の初期値
  , versus :: Maybe Versus
  -- | 表示の位置、行の数、時間。Nothing は display.json の初期値
  , display :: Maybe Display
  -- | 単語の意味を、簡素な説明で出すか。Nothing は出さない
  , brief :: Maybe Boolean
  }

-- | まだ何も選んでいないとき。
fresh :: Prefs
fresh =
  { settings: Nothing
  , sound: true
  , soundStep: Nothing
  , music: Nothing
  , musicStep: Nothing
  , seenHowTo: []
  , background: Nothing
  , surface: Nothing
  , design: Nothing
  , versus: Nothing
  , display: Nothing
  , brief: Nothing
  }

-- | 曲の id の代わりに保存する、音楽を流さないという印。
musicOff :: String
musicOff = "off"

-- | 柄の id の代わりに保存する、駒ごとに違う柄にするという印。
designMixed :: String
designMixed = "mixed"

-- | 選んだもの。選んでいないときや、選んだものが一覧からなくなったときは、先頭にする。
chosen :: forall r. Maybe String -> Array { id :: String | r } -> Maybe { id :: String | r }
chosen id options = (id >>= (withId <@> options)) <|> Array.head options

-- | 表示の位置、行の数、時間。
display :: DisplayInfo -> Prefs -> Display
display info prefs = maybe info.defaults (usable info) prefs.display

-- | 単語の意味を、簡素な説明で出すか。
brief :: Prefs -> Boolean
brief prefs = prefs.brief == Just true

-- | 流す曲。空なら流さない。
playlist :: Sound -> Prefs -> Array Tune
playlist sound prefs = case prefs.music of
  Nothing -> sound.tunes
  Just id -> Array.filter (\tune -> tune.id == id) sound.tunes

-- | 効果音のつまみの段。
effectStep :: Sound -> Prefs -> Int
effectStep sound prefs = stepOf sound sound.effectStep prefs.soundStep

-- | 音楽のつまみの段。
musicStep :: Sound -> Prefs -> Int
musicStep sound prefs = stepOf sound sound.musicStep prefs.musicStep

-- | 効果音の大きさ。切なら0。
effectVolume :: Sound -> Prefs -> Number
effectVolume sound prefs = if prefs.sound then scaled sound sound.effectVolume (effectStep sound prefs) else 0.0

-- | 音楽の大きさ。
musicVolume :: Sound -> Prefs -> Number
musicVolume sound prefs = scaled sound sound.musicVolume (musicStep sound prefs)

-- 選んだ段。選んだ後で段の数が減っていれば、収まるように丸める
stepOf :: Sound -> Int -> Maybe Int -> Int
stepOf sound initial = clamp 0 sound.volumeSteps <<< fromMaybe initial

-- いちばん上の段で full になる大きさ
scaled :: Sound -> Number -> Int -> Number
scaled sound full step = full * Int.toNumber step / Int.toNumber sound.volumeSteps
