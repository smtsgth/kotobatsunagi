-- | タイトルとプレイ画面に重ねて出す、「ルールの設定」と「設定」の中身。
-- | 選ぶと何が起きるかは、呼び出した側(UI.App)が関数で渡す。
module UI.Menu
  ( prefsPanel
  , rulesPanel
  ) where

import Prelude

import App.Load (Loaded, Paint, variables)
import App.Prefs (Prefs, chosen, designMixed, effectStep, musicOff, musicStep)
import App.Prefs as Prefs
import Core.Bundled (fill)
import Core.Config (Control(..), Hand(..), Rules, Settings, Text, allowed, boardShape, freeLetters, minWordLength, refills, startingTiles, withId)
import Core.Display (Display, Part, PartChoices, Span, fromTenths, tenths)
import Data.Array as Array
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String (joinWith)
import Data.Tuple (Tuple(..))
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import UI.Panel (attr, button, choice, choiceWith, classes, level, levelWith, only, picker)
import UI.Text (boardText, controlText, counted, directionsText, handText, hintsText, keepText, minWordLengthText, placeText, refillText, rotateText, rowsText, secondsText, shapeText, shiftText, smallText, timeLimitText)

-- -------------------------------------------------------------- ルールの設定

-- | 選択肢は rules.json の choices から作る。close は選んだまま閉じ、cancel は開く前の設定に戻して閉じる。
rulesPanel
  :: forall slots action
   . { text :: Text, rules :: Rules, settings :: Settings, choose :: Settings -> action, close :: action, cancel :: action }
  -> Array (HH.HTML slots action)
rulesPanel { text, rules, settings, choose, close, cancel } =
  [ HH.h2_ [ HH.text text.rulesHeading ]
  , rule "control" text.control choices.control (controlText text) settings.control settings { control = _ }
  , rule "time-limit" text.timeLimit choices.timeLimitSeconds (timeLimitText text) settings.timeLimitSeconds
      (withinLimit <<< settings { timeLimitSeconds = _ })
  , choiceWith { enabled: \refill -> not settings.keep && allowed settings refill, note: refillNote }
      { name: "refill"
      , label: text.refill
      , options: choices.refill
      , describe: refillText text
      , current: settings.refill
      , choose: choose <<< settings { refill = _ }
      }
  , rule "keep" text.keep choices.keep (keepText text) settings.keep settings { keep = _ }
  , rule "board" text.board choices.board.presets (boardText text) settings.board settings { board = _ }
  , side "board-columns" text.boardColumns settings.board.columns \count -> settings { board { columns = count } }
  , side "board-rows" text.boardRows settings.board.rows \count -> settings { board { rows = count } }
  , rule "shape" text.shape choices.shape (shapeText text rules) settings.shape settings { shape = _ }
  , case settings.control of
      Trace -> rule "min-word-length" text.minWordLength choices.minWordLength (minWordLengthText text) settings.minWordLength
        settings { minWordLength = _ }
      Place -> rule "min-word-length" text.minWordLength choices.place.minWordLength (minWordLengthText text) settings.place.minWordLength
        \count -> settings { place { minWordLength = count } }
      Swap -> HH.fieldset_
        [ HH.legend_ [ HH.text text.minWordLength ]
        , HH.p_ [ HH.text (counted text.minWordLengthFixed (minWordLength rules settings)) ]
        ]
  , choiceWith { enabled: const true, note: text.smallNote }
      { name: "small"
      , label: text.small
      , options: choices.small
      , describe: smallText text
      , current: settings.small
      , choose: choose <<< settings { small = _ }
      }
  , if settings.control == Trace then HH.text ""
    else rule "directions" text.directions choices.directions (directionsText text) settings.directions settings { directions = _ }
  , placing filled
  , placing shifting
  , placing rotating
  , placing hand
  , rule "hints" text.hints choices.hints (hintsText text) settings.hints settings { hints = _ }
  , HH.footer_
      [ button "cancel-rules" cancel text.cancelRules
      , button "reset-rules" (choose rules.defaults) text.resetRules
      , button "close-rules" close text.closeRules
      ]
  ]
  where
  { choices } = rules

  -- set は、選んだ値を今の設定に入れる関数
  rule :: forall a. Eq a => String -> String -> Array a -> (a -> String) -> a -> (a -> Settings) -> HH.HTML slots action
  rule name label options describe current set =
    choice { name, label, options, describe, current, choose: choose <<< set }

  -- 縦か横のマスの数を、1マスずつ選ぶつまみ
  side name label current set = level
    { name, label, least: choices.board.least, top: choices.board.most, current, choose: choose <<< set, done: Nothing }

  -- 置く操作のときだけ出す項目
  placing = only (settings.control == Place)

  -- 始めに置いてある駒。割合だけでは多さが分かりにくいので、今の盤面での数も見せる
  filled = levelWith { step: 1, shown: fill text.filledCount [ Tuple "percent" (show percent), Tuple "count" (show (startingTiles settings room)) ], note: text.filledNote }
    { name: "filled"
    , label: text.filled
    , least: choices.place.filled.least
    , top: choices.place.filled.most
    , current: percent
    , choose: \chosen -> choose settings { place { filled = chosen } }
    , done: Nothing
    }
    where
    percent = settings.place.filled
    { size, missing } = boardShape rules settings
    room = size.columns * size.rows - Array.length missing

  shifting = choiceWith { enabled: const true, note: text.shiftNote }
    { name: "shift"
    , label: text.shift
    , options: choices.shift
    , describe: shiftText text
    , current: settings.shift
    , choose: choose <<< settings { shift = _ }
    }

  rotating = choiceWith { enabled: const true, note: text.rotateNote }
    { name: "rotate"
    , label: text.rotate
    , options: choices.rotate
    , describe: rotateText text
    , current: settings.rotate
    , choose: choose <<< settings { rotate = _ }
    }

  -- 手持ち。よく使う数はボタンで、ほかの数はつまみで選ぶ
  hand = HH.div [ classes [ "group" ] ] $
    [ choiceWith { enabled: const true, note: if freeLetters settings then text.handUnused else "" }
        { name: "hand-kind"
        , label: text.hand
        , options: choices.place.hands
        , describe: handText text
        , current: settings.place.hand
        , choose: choose <<< withHand
        }
    ] <> case settings.place.hand of
      OneEach -> []
      Drawn count ->
        [ level { name: "hand-count", label: text.handSize, least: 1, top: choices.place.mostHand, current: count, choose: choose <<< withHand <<< Drawn, done: Nothing } ]
  withHand chosen = settings { place { hand = chosen } }

  -- 駒を残すときは、どの操作でも補充を変えられない。選んであった値はそのまま使う
  refillNote
    | not (refills settings) = text.refillUnused
    | settings.keep = text.refillLocked
    | otherwise = joinWith " " $
        (if Array.all (allowed settings) choices.refill then [] else [ text.refillNeedsTime ])
          <> if settings.control == Place then [ text.refillNoneForPlace ] else []

  -- 無制限のまま制限時間をなくしたら、補充を選べる値に戻す
  withinLimit changed
    | allowed changed changed.refill = changed
    | allowed changed rules.defaults.refill = changed { refill = rules.defaults.refill }
    | otherwise = changed { refill = fromMaybe changed.refill (Array.find (allowed changed) choices.refill) }

-- ---------------------------------------------------------------------- 設定

-- | 音、柄、背景、記録の消去。選ぶとすぐに効く。
-- |
-- | - change: 保存する値を変えるだけのもの
-- | - music、musicStep: 流れている曲にもかかわるもの。music は曲の id か musicOff、Nothing は順に流す
-- | - tryEffect: 効果音の音量のつまみを離したとき
prefsPanel
  :: forall slots action
   . { loaded :: Loaded
     , prefs :: Prefs
     -- 記録を消した直後か
     , cleared :: Boolean
     , change :: (Prefs -> Prefs) -> action
     , music :: Maybe String -> action
     , musicStep :: Int -> action
     , tryEffect :: action
     , clear :: action
     }
  -> Array (HH.HTML slots action)
prefsPanel { loaded, prefs, cleared, change, music, musicStep: setMusicStep, tryEffect, clear } =
  [ HH.h2_ [ HH.text text.prefs ]
  , choice
      { name: "sound"
      , label: text.sound
      , options: [ true, false ]
      , describe: if _ then text.soundOn else text.soundOff
      , current: prefs.sound
      , choose: \on -> change _ { sound = on }
      }
  , volumeLevel
      { name: "sound-volume"
      , label: text.soundVolume
      , current: effectStep sound prefs
      , choose: \step -> change _ { soundPercent = Just (Prefs.percentOf sound step) }
      , done: Just tryEffect
      }
  , choice
      { name: "music"
      , label: text.music
      , options: [ Just musicOff, Nothing ] <> map (Just <<< _.id) sound.tunes
      , describe: maybe text.musicAll tuneName
      , current: prefs.music
      , choose: music
      }
  , volumeLevel
      { name: "music-volume"
      , label: text.musicVolume
      , current: musicStep sound prefs
      , choose: setMusicStep
      , done: Nothing
      }
  , designs
  , swatches "surface" text.surface loaded.surfaces prefs.surface \id -> change _ { surface = Just id }
  , swatches "background" text.background loaded.backgrounds prefs.background \id -> change _ { background = Just id }
  , choiceWith { enabled: const true, note: text.briefNote }
      { name: "brief"
      , label: text.brief
      , options: [ false, true ]
      , describe: if _ then text.briefOn else text.briefOff
      , current: Prefs.brief prefs
      , choose: \on -> change _ { brief = Just on }
      }
  , display
  , credits
  , button "clear-records" clear text.clearRecords
  , HH.p [ attr "role" "status" ] [ HH.text (if cleared then text.cleared else "") ]
  ]
  where
  { config: config@{ text, sound, ui } } = loaded

  -- 音量のつまみ。段の番号ではなく、百分率を見せる
  volumeLevel { name, label, current, choose, done } =
    levelWith { step: 1, shown: show (Prefs.percentOf sound current) <> "%", note: "" }
      { name, label, least: 0, top: sound.volumeSteps, current, choose, done }

  tuneName id
    | id == musicOff = text.musicOff
    | otherwise = maybe id _.name (withId id sound.tunes)

  -- 背景と盤面の柄。名前だけでは選びにくいので、絵柄を見せる
  swatches :: String -> String -> Array Paint -> Maybe String -> (String -> action) -> HH.HTML slots action
  swatches name label options id choose = picker
    { name
    , label
    , kind: "swatches"
    , options
    , current: chosen id options
    , choose: choose <<< _.id
    , enabled: const true
    , note: ""
    , look: \option -> [ HH.span [ HP.style option.css ] [ HH.b_ [ HH.text option.name ] ] ]
    }

  -- 駒の柄。最後に「取り混ぜ」を足す。見本の「あ」は style.css で付ける
  designs = picker
    { name: "design"
    , label: text.design
    , kind: "faces"
    , options: map _.id loaded.designs <> [ designMixed ]
    , current: if prefs.design == Just designMixed then prefs.design else _.id <$> chosen prefs.design loaded.designs
    , choose: \id -> change _ { design = Just id }
    , enabled: const true
    , note: ""
    , look: \id -> case withId id loaded.designs of
        Just { name, face } -> [ HH.span [ classes [ "face" ], tileFace face ] [], HH.b_ [ HH.text name ] ]
        Nothing ->
          [ HH.span [ classes [ "face", "various" ] ] (map (\{ face } -> HH.i [ tileFace face ] []) (Array.take ui.designSamples loaded.designs))
          , HH.b_ [ HH.text text.designMixed ]
          ]
    }

  -- プレイ画面の表示の出し方。表示ごとに畳んでおき、選べる値が1つしかない項目は出さない
  display = HH.div [ HP.id "display", classes [ "group" ] ]
    [ HH.h3_ [ HH.text text.display ]
    , HH.p [ classes [ "small" ] ] [ HH.text text.displayNote ]
    , part "counts" text.partCounts "" none choices.counts shown.counts shown { counts = _ }
    , part "hand" text.partHand text.partHandNote none choices.hand shown.hand shown { hand = _ }
    , part "score" text.partScore text.partScoreNote none choices.score shown.score shown { score = _ }
    , part "meaning" text.partMeaning text.partMeaningNote turning choices.meaning shown.meaning shown { meaning = _ }
    , button "reset-display" (change _ { display = Nothing }) text.displayReset
    ]
    where
    { choices } = config.display
    shown = Prefs.display config.display prefs
    none = const ""
    -- 意味が欄に収まらないとき、表示時間がどう効くか
    turning timed = if timed then text.turnChosen else fill text.turnAlways [ Tuple "seconds" (secondsText text (Int.toNumber ui.turnMs / 1000.0)) ]

  -- timeNote は、時間を決めているかどうかに応じて、表示時間に添える文
  part :: String -> String -> String -> (Boolean -> String) -> PartChoices -> Part -> (Part -> Display) -> HH.HTML slots action
  part id label note timeNote options current set = HH.details [ HP.id ("display-" <> id) ]
    [ HH.summary_ [ HH.text label ]
    , only (note /= "") (HH.p [ classes [ "small" ] ] [ HH.text note ])
    , item "place" text.displayPlace options.place (placeText text) current.place current { place = _ }
    , item "rows" text.displayRows options.rows (rowsText text) current.rows current { rows = _ }
    , maybe (HH.text "") time options.seconds
    ]
    where
    save picked = change _ { display = Just (set picked) }

    -- 表示時間。次の単語まで出すか、0.1秒ずつ選んだ時間だけ出す
    time :: Span -> HH.HTML slots action
    time { least, most, usual } = HH.div [ classes [ "group" ] ] $
      [ choiceWith { enabled: const true, note: timeNote (isJust current.seconds) }
          { name: id <> "-seconds"
          , label: text.displaySeconds
          , options: [ false, true ]
          , describe: if _ then text.secondsChosen else text.secondsAlways
          , current: isJust current.seconds
          , choose: \timed -> save current { seconds = if timed then Just usual else Nothing }
          }
      ] <> maybe [] sliding current.seconds
      where
      lasting = save <<< current { seconds = _ } <<< Just <<< fromTenths
      sliding seconds =
        [ levelWith { step: 1, shown: secondsText text seconds, note: "" }
            { name: id <> "-tenths", label: text.secondsLength, least: tenths least, top: tenths most, current: tenths seconds, choose: lasting, done: Nothing }
        -- つまみでは0.1秒を合わせにくいので、1つずつ動かすボタンも置く
        , HH.div [ classes [ "nudge" ] ]
            [ nudge "less" text.secondsLess (tenths seconds - 1), nudge "more" text.secondsMore (tenths seconds + 1) ]
        ]
      nudge name words count = HH.button
        [ HP.id (id <> "-" <> name), HP.disabled (not (between (tenths least) (tenths most) count)), HE.onClick (const (lasting count)) ]
        [ HH.text words ]

    item :: forall a. Eq a => String -> String -> Array a -> (a -> String) -> a -> (a -> Part) -> HH.HTML slots action
    item name title values describe value put = only (Array.length values > 1) $ choice
      { name: id <> "-" <> name
      , label: title
      , options: values
      , describe
      , current: value
      , choose: save <<< put
      }

  -- 意味を引用した出典と、そのライセンス。引用の条件なので、いつも見られるようにする
  credits = HH.fieldset [ HP.id "meaning-sources" ]
    [ HH.legend_ [ HH.text text.meaningSources ]
    , HH.ul_ (map credit config.dictionary.meaningSources)
    , HH.p_ [ HH.text text.meaningSourcesNote ]
    ]
  credit { name, url, license, licenseUrl } = HH.li_ [ link url name, HH.text " / ", link licenseUrl license ]
  link url label = HH.a [ HP.href url, HP.target "_blank", HP.rel "noopener" ] [ HH.text label ]

  tileFace face = HP.style (variables [ Tuple "tile-face" face ])
