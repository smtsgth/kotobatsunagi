-- | 全体の画面。タイトルとプレイ画面(UI.Play)を切り替え、その上に重ねる画面を出す。
-- |
-- | 端末への保存、曲を流すこと、背景と柄を画面全体に効かせることも受け持つ。重ねる画面の中身は
-- | UI.Menu と UI.Panel にある。
-- | 保存する値は、設定(App.Prefs)、記録(Core.Records)、途中のプレイ(App.Storage の Saved)の3つ。
module UI.App (component) where

import Prelude

import App.Load (Loaded, Words, loadMeanings, loadPictures, loadWords, variables)
import App.Prefs (Prefs)
import App.Prefs as Prefs
import App.Storage (Kept, Saved)
import App.Storage as Storage
import Core.Config (Settings, freeLetters, letters, offers, tilesFor)
import Core.Meanings (Glossary(..), shortened)
import Core.Records (Records)
import Core.Records as Records
import Core.State (Setup)
import Core.Versus (Versus, offered)
import Data.Array ((!!))
import Data.Array as Array
import Data.Either (Either(..))
import Data.Int as Int
import Data.JSDate as JSDate
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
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
import UI.Browser (followVisibility, playEffect, playMusic, renew, renewed, setMusicVolume)
import UI.Menu (prefsPanel, rulesPanel)
import UI.Panel (attr, button, classes, dialog, failure, given, howTo, question)
import UI.Play as Play
import UI.Text (dateText, entryText, summary)
import UI.Versus (mindPanel, named, versusPanel)

-- | 下に出している画面。
data Screen
  = Title
  -- | 始めたときのルールの設定などと、始め方。途中で設定を変えても、続いているプレイには効かない
  | Playing Setup Play.Start

-- | 今の画面の上に重ねるもの。
data Overlay
  -- | 開いたときの設定。「戻る」で、これに戻す
  = EditRules Settings
  -- | 閉じたら、そのまま1人(Just Nothing)か対戦で始めるか。Nothing なら始めない
  | HowTo (Maybe (Maybe Versus))
  -- | 記録を消した直後か
  | EditPrefs Boolean
  | AskClear
  -- | 途中のプレイを捨てて、1人か対戦で始めるか
  | AskDiscard (Maybe Versus)
  | EditVersus
  -- | 何番目の席の CPU か
  | EditMind Int
  -- | 始めるボタンを押したが、単語の一覧がまだ届いていない。届いたら、この設定と始め方で始める
  | AwaitWords Settings Play.Start

-- | 画面が覚えておくこと。
type State =
  { loaded :: Loaded
  -- 後から届く。problems は、届かなかったわけ
  , words :: Maybe Words
  , problems :: Array String
  , glossary :: Glossary
  , prefs :: Prefs
  , settings :: Settings
  , versus :: Versus
  , records :: Records
  , saved :: Maybe Saved
  , screen :: Screen
  , overlay :: Maybe Overlay
  -- まだ曲を流し始めていない
  , silent :: Boolean
  }

-- | 触れると起きること。応答は handleAction にある。
data Action
  = Initialize
  -- 新しく、1人か対戦で始める。途中のプレイがあれば、先に確かめる
  | Start (Maybe Versus)
  -- 途中のプレイを捨てて始める
  | Discard (Maybe Versus)
  | Resume Saved
  | Open Overlay
  | Close
  -- 「ルールの設定」で選んだ
  | Choose Settings
  -- 「ルールの設定」で選んだものをやめて、開く前の設定に戻す
  | CancelRules Settings
  -- 「対戦の設定」で選んだ
  | ChooseVersus Versus
  -- 「設定」の画面。選ぶとすぐに効き、保存する。曲にかかわるもの以外は Change にまとめる
  | Change (Prefs -> Prefs)
  | SetMusic (Maybe String)
  | SetMusicStep Int
  | TryEffect
  -- 画面のどこかに初めて触れた
  | FirstTouch
  | ClearRecords
  | FromPlay Play.Output

-- | 中に置く画面。プレイ画面が1つだけ。
type Slots = (play :: forall query. H.Slot query Play.Output Unit)

-- | 読み込んだ設定と、端末に保存してあった値。
type Input = { loaded :: Loaded, kept :: Kept }

-- | 全体の画面。Main が、設定を読み終えてから1度だけ作る。
component :: forall query output m. MonadAff m => H.Component query Input output m
component = H.mkComponent
  { initialState
  , render
  , eval: H.mkEval H.defaultEval { handleAction = handleAction, initialize = Just Initialize }
  }

-- | 保存してある値は、最初に描く前に入れる。後から入れると、選んだ背景に替わる前の画面が一瞬見える。
initialState :: Input -> State
initialState { loaded, kept } =
  { loaded
  , words: Nothing
  , problems: []
  , glossary: Loading
  , prefs: fromMaybe Prefs.fresh kept.prefs
  , settings: fromMaybe rules.defaults (Array.find (offers rules) (Array.fromFoldable (kept.prefs >>= _.settings)))
  , versus: fromMaybe versus.defaults (Array.find (offered versus) (Array.fromFoldable (kept.prefs >>= _.versus)))
  , records: fromMaybe Object.empty kept.records
  , saved: Array.find resumable (Array.fromFoldable kept.game)
  , screen: Title
  , overlay: Nothing
  , silent: true
  }
  where
  { rules, versus } = loaded.config

  -- 補充なしで配られた駒を置いていた頃の続きは、今のルールでは続けられない
  resumable { settings, state } =
    offers rules settings && not (freeLetters settings && not (Array.null state.hand))

-- | 背景の上に、今の画面を描き、重ねる画面があればその上に描く。
render :: forall m. MonadAff m => State -> H.ComponentHTML Action Slots m
render { loaded, problems, glossary, prefs, settings, versus, records, saved, screen, overlay } =
  if not (Array.null problems) then failure problems
  else HH.div [ HP.id "app", HE.onClick (const FirstTouch), HP.style (joinWith ";" paints), classes (given mixed "mixed") ]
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
    Playing setup start ->
      HH.slot (Proxy :: Proxy "play") unit Play.component
        { setup
        , text
        , glossary: shortened (Prefs.brief prefs) glossary
        , brief: Prefs.brief prefs
        , ui: loaded.config.ui
        , versus: loaded.config.versus
        , display: Prefs.display loaded.config.display prefs
        , start
        , sound: loaded.config.sound
        , volume: Prefs.effectVolume loaded.config.sound prefs
        , designs: Array.length loaded.designs
        , best: Records.best rules setup.settings records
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
      , button "start" (Start Nothing) text.start
      , button "open-versus" (Open EditVersus) text.versus
      , button "open-rules" (Open (EditRules settings)) text.openRules
      , HH.footer_
          [ button "open-how-to" (Open (HowTo Nothing)) text.howTo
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
    Just (EditRules before) -> dialog false (rulesPanel { text, rules, settings, choose: Choose, close: Close, cancel: CancelRules before })
    Just (HowTo _) -> dialog true (howTo text rules playing <> [ closing ])
    Just (EditPrefs cleared) -> dialog true
      ( prefsPanel
          { loaded, prefs, cleared, change: Change, music: SetMusic, musicStep: SetMusicStep, tryEffect: TryEffect, clear: Open AskClear }
          <> [ closing ]
      )
    Just AskClear -> dialog true (question text text.confirmClear ClearRecords (Open (EditPrefs false)))
    Just (AskDiscard opponents) -> dialog false (question text text.confirmDiscard (Discard opponents) Close)
    Just EditVersus -> dialog false
      ( versusPanel
          { text
          , info: loaded.config.versus
          , versus
          , summary: summary text rules settings
          , choose: ChooseVersus
          , openMind: Open <<< EditMind
          , start: Start (Just (named text versus))
          , close: Close
          }
      )
    Just (EditMind index) -> case versus.seats !! index of
      Just seat -> dialog false
        ( mindPanel
            { text
            , info: loaded.config.versus
            , index
            , seat
            , choose: \changed -> ChooseVersus versus { seats = fromMaybe versus.seats (Array.updateAt index changed versus.seats) }
            , close: Open EditVersus
            }
        )
      Nothing -> HH.text ""
    Just (AwaitWords _ _) -> dialog false [ HH.p [ HP.id "loading-words", attr "role" "status" ] [ HH.text text.loadingWords ], closing ]

  closing = HH.footer_ [ button "close" Close text.close ]

  -- 途中のプレイは、始めたときの設定のまま続く
  playing = case screen of
    Playing setup _ -> setup.settings
    Title -> settings

-- ------------------------------------------------------------- 操作への応答

-- | 操作に応じて、覚えていることを変え、保存し、音を鳴らす。
handleAction :: forall output m. MonadAff m => Action -> H.HalogenM State Action Slots output m Unit
handleAction = case _ of
  Initialize -> do
    H.liftEffect followVisibility
    config <- H.gets _.loaded.config
    -- 遊び始めるのに要るものから順に読む
    H.liftAff (loadWords config) >>= case _ of
      Left problems -> do
        renewing <- H.liftEffect renew
        unless renewing (H.modify_ _ { problems = problems })
      Right words -> do
        { overlay } <- H.modify _ { words = Just words }
        case overlay of
          Just (AwaitWords settings start) -> enter settings start
          _ -> pure unit
        H.liftEffect (renewed *> loadPictures config)
        glossary <- H.liftAff (loadMeanings config)
        H.modify_ _ { glossary = glossary }

  Start opponents -> do
    saved <- H.gets _.saved
    H.modify_ _ { overlay = Nothing }
    if isJust saved then handleAction (Open (AskDiscard opponents)) else begin opponents

  Discard opponents -> do
    forget
    H.modify_ _ { overlay = Nothing }
    begin opponents

  Resume { settings, state, match } -> enter settings (Play.Resume { state, match })

  Open overlay -> H.modify_ _ { overlay = Just overlay }

  Close -> do
    { overlay, settings } <- H.get
    H.modify_ _ { overlay = Nothing }
    case overlay of
      Just (HowTo (Just opponents)) -> do
        changePrefs \prefs -> prefs { seenHowTo = Array.snoc prefs.seenHowTo settings.control }
        begin opponents
      _ -> pure unit

  Choose settings -> do
    H.modify_ _ { settings = settings }
    changePrefs _ { settings = Just settings }

  CancelRules before -> do
    changed <- H.gets (notEq before <<< _.settings)
    when changed (handleAction (Choose before))
    handleAction Close

  ChooseVersus versus -> do
    H.modify_ _ { versus = versus }
    changePrefs _ { versus = Just versus }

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
    H.liftEffect (playEffect sound.playback (Prefs.effectVolume sound prefs) sound.effects.made)

  SetMusicStep step -> do
    { loaded: { config: { sound } } } <- H.get
    changePrefs _ { musicPercent = Just (Prefs.percentOf sound step) }
    { prefs } <- H.get
    H.liftEffect (setMusicVolume (Prefs.musicVolume sound prefs))

  ClearRecords -> do
    H.liftEffect (Storage.remove Storage.records)
    H.modify_ _ { records = Object.empty, overlay = Just (EditPrefs true) }

  FromPlay output -> case output of
    Play.Progress { state, match } -> whilePlaying \settings -> do
      let saved = { settings, state, match }
      H.modify_ _ { saved = Just saved }
      H.liftEffect (Storage.save Storage.game saved)
    Play.Ended { state, match } -> whilePlaying \settings -> do
      forget
      -- 対戦の得点は全員の合計なので、1人の記録には入れない
      when (state.score > 0 && isNothing match) do
        { records, loaded: { config: { rules, text } } } <- H.get
        date <- dateText text <$> today
        let added = Records.insert rules settings (Records.entryOf date state) records
        H.modify_ _ { records = added }
        H.liftEffect (Storage.save Storage.records added)
    Play.OpenHowTo -> handleAction (Open (HowTo Nothing))
    Play.OpenPrefs -> handleAction (Open (EditPrefs false))
    Play.ToTitle -> H.modify_ _ { screen = Title }
  where
  -- 選んである曲を、今の音量で流し始める
  music = do
    { prefs, loaded: { config: { sound } } } <- H.get
    H.liftEffect (playMusic sound.playback (Prefs.musicVolume sound prefs) (Prefs.playlist sound prefs))

  -- プレイ画面に移る。単語の一覧がまだなら、届くまで待つ
  enter settings start = do
    { words, loaded: { config: { rules, tiles } } } <- H.get
    H.modify_ case words of
      Just { dictionary, plain, easy } -> _
        { screen = Playing { rules, settings, tiles: tilesFor settings tiles, dictionary: if settings.small then dictionary else plain, easy } start
        , overlay = Nothing
        }
      Nothing -> _ { overlay = Just (AwaitWords settings start) }

  -- その操作で初めて遊ぶときは、先に遊び方を見せる
  begin opponents = do
    { prefs, settings } <- H.get
    if Array.elem settings.control prefs.seenHowTo then do
      seed <- H.liftEffect (randomInt 0 top)
      enter settings (Play.New seed opponents)
    else H.modify_ _ { overlay = Just (HowTo (Just opponents)) }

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
    Playing { settings } _ -> run settings
    Title -> pure unit

-- | 端末の時計での今日。JavaScript の月は 0 から始まるので、1 を足す。
today :: forall m. MonadEffect m => m { year :: Int, month :: Int, day :: Int }
today = H.liftEffect do
  date <- JSDate.now
  year <- JSDate.getFullYear date
  month <- JSDate.getMonth date
  day <- JSDate.getDate date
  pure { year: Int.round year, month: Int.round month + 1, day: Int.round day }
