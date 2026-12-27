-- | 全体の画面。タイトルとプレイ画面(UI.Play)を切り替え、その上に重ねる画面を出す。
-- |
-- | 端末への保存、曲を流すこと、背景と柄を画面全体に効かせることも受け持つ。重ねる画面の中身は
-- | UI.Menu と UI.Panel にある。
-- | 保存する値は、設定(App.Prefs)、記録(Core.Records)、途中のプレイ(App.Storage の Saved)の3つ。
module UI.App (component) where

import Prelude

import App.Load (Loaded, loadMeanings, variables)
import App.Prefs (Prefs)
import App.Prefs as Prefs
import App.Storage (Saved)
import App.Storage as Storage
import Core.Config (Settings, freeLetters, letters, offers)
import Core.Meanings (Glossary(..))
import Core.Records (Records)
import Core.Records as Records
import Data.Array as Array
import Data.Foldable (for_)
import Data.Int as Int
import Data.JSDate as JSDate
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.String (joinWith)
import Data.Tuple (Tuple(..))
import Effect.Aff.Class (class MonadAff)
import Effect.Class (class MonadEffect)
import Effect.Random (randomInt)
import Foreign.Object as Object
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Type.Proxy (Proxy(..))
import UI.Browser (followVisibility, playEffect, playMusic, setMusicVolume)
import UI.Menu (prefsPanel, rulesPanel)
import UI.Panel (attr, button, classes, dialog, given, howTo, question)
import UI.Play as Play
import UI.Text (entryText, summary)

-- | 下に出している画面。
data Screen
  = Title
  -- | 始めたときのルールの設定と、始め方。途中で設定を変えても、続いているプレイには効かない
  | Playing Settings Play.Start

-- | 今の画面の上に重ねるもの。
data Overlay
  = EditRules
  -- | 閉じたら、そのまま始めるか
  | HowTo Boolean
  -- | 記録を消した直後か
  | EditPrefs Boolean
  | AskClear
  | AskDiscard

type State =
  { loaded :: Loaded
  , glossary :: Glossary
  , prefs :: Prefs
  , settings :: Settings
  , records :: Records
  , saved :: Maybe Saved
  , screen :: Screen
  , overlay :: Maybe Overlay
  -- まだ曲を流し始めていない
  , silent :: Boolean
  }

data Action
  = Initialize
  -- 新しく始める。途中のプレイがあれば、先に確かめる
  | Start
  -- 途中のプレイを捨てて始める
  | Discard
  | Resume Saved
  | Open Overlay
  | Close
  -- 「ルールの設定」で選んだ
  | Choose Settings
  -- 「設定」の画面。選ぶとすぐに効き、保存する。曲にかかわるもの以外は Change にまとめる
  | Change (Prefs -> Prefs)
  | SetMusic (Maybe String)
  | SetMusicStep Int
  | TryEffect
  -- 画面のどこかに初めて触れた
  | FirstTouch
  | ClearRecords
  | FromPlay Play.Output

type Slots = (play :: forall query. H.Slot query Play.Output Unit)

component :: forall query output m. MonadAff m => H.Component query Loaded output m
component = H.mkComponent
  { initialState: \loaded ->
      { loaded
      , glossary: Loading
      , prefs: Prefs.fresh
      , settings: loaded.config.rules.defaults
      , records: Object.empty
      , saved: Nothing
      , screen: Title
      , overlay: Nothing
      , silent: true
      }
  , render
  , eval: H.mkEval H.defaultEval { handleAction = handleAction, initialize = Just Initialize }
  }

render :: forall m. MonadAff m => State -> H.ComponentHTML Action Slots m
render { loaded, glossary, prefs, settings, records, saved, screen, overlay } =
  HH.div [ HP.id "app", HE.onClick (const FirstTouch), HP.style (joinWith ";" paints), classes (given mixed "mixed") ]
    [ HH.div [ HP.id "backdrop" ] [], base, maybeOverlay ]
  where
  { rules, text } = loaded.config

  -- 選んだ背景と柄を CSS の変数にする。取り混ぜのときの駒の面は、駒ごとに UI.Play.View が決める
  mixed = prefs.design == Just Prefs.designMixed
  paints =
    Array.catMaybes
      [ _.css <$> Prefs.chosen prefs.background loaded.backgrounds
      , _.css <$> Prefs.chosen prefs.surface loaded.surfaces
      , (\{ face } -> variables [ Tuple "tile-face" face ]) <$> Prefs.chosen prefs.design loaded.designs
      ] <> map _.css loaded.designs

  base = case screen of
    Title -> title
    Playing chosen start ->
      HH.slot (Proxy :: Proxy "play") unit Play.component
        { setup: { rules, settings: chosen, tiles: loaded.config.tiles, dictionary: loaded.dictionary, easy: loaded.easy }
        , text
        , glossary
        , ui: loaded.config.ui
        , start
        , effects: loaded.config.sound.effects
        , volume: Prefs.effectVolume loaded.config.sound prefs
        , designs: Array.length loaded.designs
        , best: Records.best rules chosen records
        }
        FromPlay

  title =
    HH.main_
      [ HH.h1 [ attr "aria-label" text.title ]
          (map (\letter -> HH.span [ attr "aria-hidden" "true" ] [ HH.text letter ]) (letters text.title))
      , HH.p [ HP.id "summary" ] [ HH.text (summary text rules settings) ]
      , case saved of
          Just game -> button "resume" (Resume game) text.resume
          Nothing -> HH.text ""
      , button "start" Start text.start
      , button "open-rules" (Open EditRules) text.openRules
      , HH.footer_
          [ button "open-how-to" (Open (HowTo false)) text.howTo
          , button "open-prefs" (Open (EditPrefs false)) text.prefs
          ]
      , HH.section [ HP.id "records" ]
          [ HH.h2_ [ HH.text text.records ]
          , case Records.for rules settings records of
              [] -> HH.p_ [ HH.text text.noRecords ]
              entries -> HH.ol_ (map (\entry -> HH.li_ [ HH.text (entryText text entry) ]) entries)
          ]
      ]

  maybeOverlay = case overlay of
    Nothing -> HH.text ""
    Just EditRules -> dialog false (rulesPanel { text, rules, settings, choose: Choose, close: Close })
    Just (HowTo _) -> dialog true (howTo text rules playing <> [ closing ])
    Just (EditPrefs cleared) -> dialog true
      ( prefsPanel
          { loaded, prefs, cleared, change: Change, music: SetMusic, musicStep: SetMusicStep, tryEffect: TryEffect, clear: Open AskClear }
          <> [ closing ]
      )
    Just AskClear -> dialog true (question text text.confirmClear ClearRecords (Open (EditPrefs false)))
    Just AskDiscard -> dialog false (question text text.confirmDiscard Discard Close)

  closing = HH.footer_ [ button "close" Close text.close ]

  -- 途中のプレイは、始めたときの設定のまま続く
  playing = case screen of
    Playing chosen _ -> chosen
    Title -> settings

-- ------------------------------------------------------------- 操作への応答

handleAction :: forall output m. MonadAff m => Action -> H.HalogenM State Action Slots output m Unit
handleAction = case _ of
  Initialize -> do
    H.liftEffect followVisibility
    config <- H.gets _.loaded.config
    let rules = config.rules
    void $ H.fork do
      glossary <- H.liftAff (loadMeanings config)
      H.modify_ _ { glossary = glossary }
    prefs <- H.liftEffect (Storage.load Storage.prefs)
    records <- H.liftEffect (Storage.load Storage.records)
    saved <- H.liftEffect (Storage.load Storage.game)
    for_ prefs \stored -> H.modify_ _
      { prefs = stored
      , settings = fromMaybe rules.defaults (Array.find (offers rules) (Array.fromFoldable stored.settings))
      }
    for_ records \stored -> H.modify_ _ { records = stored }
    H.modify_ _ { saved = Array.find (resumable rules) (Array.fromFoldable saved) }

  Start -> do
    saved <- H.gets _.saved
    if isJust saved then handleAction (Open AskDiscard) else begin

  Discard -> do
    forget
    H.modify_ _ { overlay = Nothing }
    begin

  Resume saved -> H.modify_ _ { screen = Playing saved.settings (Play.Resume saved.state) }

  Open overlay -> H.modify_ _ { overlay = Just overlay }

  Close -> do
    { overlay, settings } <- H.get
    H.modify_ _ { overlay = Nothing }
    case overlay of
      Just (HowTo true) -> do
        changePrefs \prefs -> prefs { seenHowTo = Array.snoc prefs.seenHowTo settings.control }
        begin
      _ -> pure unit

  Choose settings -> do
    H.modify_ _ { settings = settings }
    changePrefs _ { settings = Just settings }

  Change change -> changePrefs change

  -- ブラウザは、最初に触れられるまで音を出せない
  FirstTouch -> do
    waiting <- H.gets _.silent
    when waiting do
      H.modify_ _ { silent = false }
      music

  SetMusic id -> do
    changePrefs _ { music = id }
    H.modify_ _ { silent = false }
    music

  -- 新しい音量を耳で確かめられるようにする
  TryEffect -> do
    { prefs, loaded: { config: { sound } } } <- H.get
    H.liftEffect (playEffect (Prefs.effectVolume sound prefs) sound.effects.made)

  SetMusicStep step -> do
    changePrefs _ { musicStep = Just step }
    { prefs, loaded: { config: { sound } } } <- H.get
    H.liftEffect (setMusicVolume (Prefs.musicVolume sound prefs))

  ClearRecords -> do
    H.liftEffect (Storage.remove Storage.records)
    H.modify_ _ { records = Object.empty, overlay = Just (EditPrefs true) }

  FromPlay output -> case output of
    Play.Progress state -> whilePlaying \settings -> do
      let saved = { settings, state }
      H.modify_ _ { saved = Just saved }
      H.liftEffect (Storage.save Storage.game saved)
    Play.Ended state -> whilePlaying \settings -> do
      forget
      when (state.score > 0) do
        { records, loaded: { config: { rules } } } <- H.get
        date <- today
        let added = Records.insert rules settings (Records.entryOf date state) records
        H.modify_ _ { records = added }
        H.liftEffect (Storage.save Storage.records added)
    Play.OpenHowTo -> handleAction (Open (HowTo false))
    Play.OpenPrefs -> handleAction (Open (EditPrefs false))
    Play.ToTitle -> H.modify_ _ { screen = Title }
  where
  -- 選んである曲を、今の音量で流し始める
  music = do
    { prefs, loaded: { config: { sound } } } <- H.get
    H.liftEffect (playMusic sound.playback (Prefs.musicVolume sound prefs) (Prefs.playlist sound prefs))

  -- 補充なしで配られた駒を置いていた頃の続きは、今のルールでは続けられない
  resumable rules { settings, state } =
    offers rules settings && not (freeLetters settings && not (Array.null state.hand))

  -- その操作で初めて遊ぶときは、先に遊び方を見せる
  begin = do
    { prefs, settings } <- H.get
    if Array.elem settings.control prefs.seenHowTo then do
      seed <- H.liftEffect (randomInt 0 top)
      H.modify_ _ { screen = Playing settings (Play.New seed) }
    else H.modify_ _ { overlay = Just (HowTo true) }

  -- 途中のプレイを捨てる
  forget = do
    H.liftEffect (Storage.remove Storage.game)
    H.modify_ _ { saved = Nothing }

  -- 設定を変えて保存する
  changePrefs change = do
    prefs <- H.gets (change <<< _.prefs)
    H.modify_ _ { prefs = prefs }
    H.liftEffect (Storage.save Storage.prefs prefs)

  -- プレイ画面からの知らせは、始めたときの設定と合わせて使う
  whilePlaying run = H.gets _.screen >>= case _ of
    Playing settings _ -> run settings
    Title -> pure unit

-- | 端末の時計での今日の日付。
today :: forall m. MonadEffect m => m String
today = H.liftEffect do
  date <- JSDate.now
  year <- JSDate.getFullYear date
  month <- JSDate.getMonth date
  day <- JSDate.getDate date
  pure (joinWith "/" (map (show <<< Int.round) [ year, month + 1.0, day ]))
