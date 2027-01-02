-- | PureScript のライブラリにない、または誤りがあるブラウザの機能を、Browser.js で補う。
-- |
-- | - Web Audio で曲と効果音を鳴らす(波形の計算は Synth.js)
-- | - 盤面を、枠の中で動かし、拡大や縮小をする
-- | - 前の版のファイルが残っていても、合うものを読む
-- | - 絵柄を先に読んでおく
-- | - 意味が欄に収まるかを測る
-- | - 画面が隠れているかを調べる。web-html 4.1.1 の visibilityState は、誤って readyState を返すので使えない
module UI.Browser
  ( ZoomLimits
  , addressOf
  , arrowRoom
  , breathe
  , followFingers
  , followVisibility
  , followWheel
  , isHidden
  , isPrimary
  , keepPictures
  , letterFonts
  , marked
  , panBy
  , playEffect
  , playMusic
  , renew
  , renewed
  , reveal
  , setMusicVolume
  , showStart
  , zoomBy
  , zoomable
  ) where

import Prelude

import Core.Sound (Note, Playback, Score, Tune)
import Data.Array as Array
import Data.Either (Either(..))
import Effect (Effect)
import Effect.Aff (Aff, makeAff, nonCanceler)
import Web.DOM.Element (Element)
import Web.Event.Event (Event)
import Web.Event.EventTarget (EventTarget)

-- | 長い計算の合間に1度手を休め、画面の描画や操作への応答を先に済ませてもらう。
-- | delay は、くり返すと1度に4ミリ秒以上待たされるが、こちらはほかに仕事がなければすぐに戻る。
breathe :: Aff Unit
breathe = makeAff \done -> breatheImpl (done (Right unit)) $> nonCanceler

foreign import breatheImpl :: Effect Unit -> Effect Unit

-- | 効果音の音を、今から鳴らす。始めの引数は流し方、次は大きさ。
foreign import playNotes :: Playback -> Number -> Array Note -> Effect Unit
-- | 譜面を順に、終わりなく流す。前に流していたものは止まる。
foreign import playTunes :: Playback -> Number -> Array Score -> Effect Unit

-- | public/ から見た場所を、完全な URL に直す。
foreign import addressOf :: String -> String

-- | public/ から見た場所に、中身の印を付ける。ブラウザに残った前の版を読まないようにするため。
foreign import marked :: String -> String

-- | 設定か単語の一覧が使えないとき、ページを1度だけ開き直す。ブラウザに残った前の版のページが、新しいファイルを
-- | 読んだのなら、これで直る。開き直すなら true、もう試したか通信が切れていれば false。
foreign import renew :: Effect Boolean

-- | すべて読めたので、次に使えないことがあれば、また開き直せるようにする。
foreign import renewed :: Effect Unit

-- | 画像を読み、画面を閉じるまで持っておく。
foreign import keepPictures :: Array String -> Effect Unit

-- | 書体のファイルを読み終えると loadingdone を知らせるもの。
foreign import letterFonts :: Effect EventTarget

-- | 1本目の指かマウスの出来事か。
foreign import isPrimary :: Event -> Boolean

-- | 拡大と縮小の限りと、ホイールの効き方。意味は Core.Config の Ui にある。
type ZoomLimits r = { zoomMinTilePx :: Int, zoomMaxTilePx :: Int, zoomStep :: Number, zoomWheelPx :: Int | r }

-- 拡大の割合は、枠の要素の --zoom に入れる。指が動くたびに変わるので、画面全体は作り直さない

-- | 2本の指で、枠の中の盤面を動かし、拡大や縮小をできるようにする。枠を作ったときに1度だけ呼ぶ。
foreign import followFingers :: forall r. ZoomLimits r -> Element -> Effect Unit

-- | Ctrl を押しながらのホイールで、拡大や縮小をできるようにする。枠を作ったときに1度だけ呼ぶ。
foreign import followWheel :: forall r. ZoomLimits r -> Element -> Effect Unit

-- | 見えている所の真ん中を保って、駒の大きさを何倍かにする。
foreign import zoomBy :: forall r. ZoomLimits r -> Element -> Number -> Effect Unit

-- | まだ縮小できるか、拡大できるか。
foreign import zoomable :: forall r. ZoomLimits r -> Element -> Effect { smaller :: Boolean, larger :: Boolean }

-- | 矢印のボタンを出すために、枠を低くしている分(px)。
foreign import arrowRoom :: Element -> Effect Number

-- | 枠の大きさに対する割合で、右と下へ動かす。負なら左と上。始めの数は、動かし終わるまでの時間(ミリ秒)。
foreign import panBy :: Int -> Element -> Number -> Number -> Effect Unit

-- | 始めの大きさに戻し、盤面の真ん中が見えるように動かす。プレイを始めるときに呼ぶ。
foreign import showStart :: Element -> Effect Unit

-- | 盤面の左上から測った割合(0〜1)の場所が、見えるように動かす。見えていれば動かさない。
foreign import reveal :: Element -> Number -> Number -> Effect Unit

-- | 別のタブやアプリに切り替えられ、画面が見えていないか。
foreign import isHidden :: Effect Boolean

-- | 画面が隠れたら曲を止め、戻ったら続ける。始めに1度だけ呼ぶ。
foreign import followVisibility :: Effect Unit

-- | 流れている曲の音量を変える。流れていなければ何もしない。
foreign import setMusicVolume :: Number -> Effect Unit

-- | 効果音を、流れている曲に重ねて鳴らす。大きさが 0 なら何もしない。
playEffect :: Playback -> Number -> Score -> Effect Unit
playEffect playback volume score = when (volume > 0.0) (playNotes playback volume score.notes)

-- | 曲を順に、終わりなく流す。前の曲は止まる。空なら止めるだけ。
playMusic :: Playback -> Number -> Array Tune -> Effect Unit
playMusic playback volume tunes =
  playTunes playback volume (tunes >>= \tune -> Array.replicate tune.repeat tune.score)
