-- | PureScript のライブラリにない、または誤りがあるブラウザの機能を、Browser.js で補う。
-- |
-- | - Web Audio で曲と効果音を鳴らす(波形の計算は Synth.js)
-- | - 画面が隠れているかを調べる。web-html 4.1.1 の visibilityState は、誤って readyState を返すので使えない
module UI.Browser
  ( followVisibility
  , isHidden
  , playEffect
  , playMusic
  , setMusicVolume
  ) where

import Prelude

import Core.Sound (Note, Playback, Score, Tune)
import Data.Array as Array
import Effect (Effect)

foreign import playNotes :: Number -> Array Note -> Effect Unit
foreign import playTunes :: Playback -> Number -> Array Score -> Effect Unit

-- | 別のタブやアプリに切り替えられ、画面が見えていないか。
foreign import isHidden :: Effect Boolean

-- | 画面が隠れたら曲を止め、戻ったら続ける。始めに1度だけ呼ぶ。
foreign import followVisibility :: Effect Unit

-- | 流れている曲の音量を変える。流れていなければ何もしない。
foreign import setMusicVolume :: Number -> Effect Unit

-- | 効果音を、流れている曲に重ねて鳴らす。大きさが 0 なら何もしない。
playEffect :: Number -> Score -> Effect Unit
playEffect volume score = when (volume > 0.0) (playNotes volume score.notes)

-- | 曲を順に、終わりなく流す。前の曲は止まる。空なら止めるだけ。
playMusic :: Playback -> Number -> Array Tune -> Effect Unit
playMusic playback volume tunes =
  playTunes playback volume (tunes >>= \tune -> Array.replicate tune.repeat tune.score)
