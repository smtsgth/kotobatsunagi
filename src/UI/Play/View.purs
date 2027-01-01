-- | プレイ画面の、持っている値、起きる操作、見た目。
-- |
-- | 前半は型で、画面が覚えておくこと(State)と、触れると起きること(Action)を並べる。
-- | 後半の render は、State から画面を作るだけで、何も変えない。操作への応答は UI.Play にある。
module UI.Play.View
  ( Action(..)
  , End(..)
  , Held
  , Input
  , Message
  , Output(..)
  , Phase(..)
  , Progress
  , Question(..)
  , Start(..)
  , State
  , Writing
  , boardRef
  , meaningLines
  , render
  , selected
  , viewRef
  , wordRef
  ) where

import Prelude

import App.Load (variables)
import Core.Board (Area, Pos, Tile, tileAt)
import Core.Bundled (fill)
import Core.Config (Amount(..), Hand(..), Text, Ui)
import Core.Config as Config
import Core.Cpu (Mind)
import Core.Display (Display, Part, Place(..), placeName)
import Core.Game (Game)
import Core.Match (Finish(..), Match, current, rank, winners)
import Core.Meanings (Glossary)
import Core.Sound (Sound)
import Core.State (Hint, Setup, WordMade)
import Core.State (State) as S
import Core.Versus (Versus, VersusInfo)
import Data.Array ((!!))
import Data.Array as Array
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String (joinWith)
import Data.Tuple (Tuple(..))
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Elements.Keyed as HK
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import UI.Gesture (Gesture, Point)
import UI.Play.Board (cellLayer, face, position, tileLayer)
import UI.BriefLine (briefLine)
import UI.Panel (attr, button, classes, dialog, given, only, question)
import UI.Text (Line, clockText, counted, explanation, lineText, nameText, scoreText, summary, turnLeftText, wordText)
import Web.Event.Event (Event, EventType(..)) as Web

-- --------------------------------------------------------------------- 型

-- | 親(UI.App)から受け取るもの。volume は効果音の大きさで 0 なら鳴らさない。
-- | display は表示の位置、行の数、時間。designs は駒の柄の数、best はこの設定での最高点。
type Input =
  { setup :: Setup
  , text :: Text
  , glossary :: Glossary
  -- 意味を簡素な説明で出すか。glossary は、その説明を引くようになっている
  , brief :: Boolean
  , ui :: Ui
  , versus :: VersusInfo
  , display :: Display
  , start :: Start
  , sound :: Sound
  , volume :: Number
  , designs :: Int
  , best :: Maybe Int
  }

-- | 乱数の種から新しく始めるか、保存してある状態から続けるか。Versus か match があれば対戦になる。
data Start = New Int (Maybe Versus) | Resume Progress

-- | 続きに要るもの。1人のプレイでは match が Nothing。
type Progress = { state :: S.State, match :: Maybe Match }

-- | 親に伝えること。Progress は状態が変わるたび、Ended は終わったときに1度だけ送る。
-- | 保存と、上に重ねる画面は、呼び出した側が受け持つ。
data Output
  = Progress Progress
  | Ended Progress
  | OpenHowTo
  | OpenPrefs
  | ToTitle

-- | Idle 以外の間は、駒の操作を受け付けない。
data Phase
  = Idle
  -- | CPU が考えている間。時計は進み、中断できる
  | Thinking
  -- | 駒が動いている間
  | Moving
  -- | 作れなかった経路を震わせている間
  | Shaking (Array Pos)
  -- | 番号の駒が消えている間。残す設定では、光っている間
  | Vanishing (Array Int)
  -- | 盤面を隠し、時計を止めている間
  | Paused
  | Asking Question
  | Over End

derive instance Eq Phase

-- | 確かめてから行うこと。
data Question = AskRestart | AskQuit

derive instance Eq Question

-- | 終わった理由。結果の見出しに使う。
data End = NoMoves | ByPlayer | TimeUp | Matched Finish

derive instance Eq End

-- | 手持ちから選んだ駒。at は、押したまま動かしている間の指の位置。
type Held = { id :: Int, at :: Maybe Point }

-- | 好きな文字を置くマスと、確定する前の文字。
type Writing = { pos :: Pos, letter :: Maybe String }

-- | 盤面の上のひとこと。made は1手で作った単語で、すべて並べる。note はそのほかの文。
type Message = { made :: Array WordMade, note :: String }

-- | 画面が覚えておくこと。遊びの状態(game)のほかは、見た目と進行のためのもの。
type State =
  { input :: Input
  -- 最高点を更新したか。結果の画面で使う
  , newBest :: Boolean
  , game :: Game
  -- 対戦の様子。1人のプレイでは Nothing
  , match :: Maybe Match
  -- CPU の頭の中。席の種ごとに、最初に番が来たときに用意する
  , minds :: Array { seed :: Int, mind :: Mind }
  -- CPU が考えている処理。中断や時間切れで止める
  , pondering :: Maybe H.ForkId
  -- 残りの手の数。数えるのに時間がかかるので、1手ごとに1度だけ数えて覚えておく
  , movesLeft :: Int
  , gesture :: Gesture
  , held :: Maybe Held
  , writing :: Maybe Writing
  -- 文字を選ぶ一覧の、何枚目を開いているか
  , keyPage :: Int
  -- 押している間の、最後の指の位置。押していなければ Nothing
  , lastPoint :: Maybe Point
  , phase :: Phase
  -- 盤面の上のひとこと
  , message :: Message
  -- 作った単語の並びを、盤面の上まで広げて見せているか
  , unfolded :: Boolean
  -- 意味を出している単語。最後に単語ができた手の分
  , explained :: Array String
  -- その意味を欄に収まるように分けたものと、今見せている番号
  , pages :: Array (Array Line)
  , page :: Int
  -- 選んだ表示時間が過ぎて、消したもの
  , faded :: { score :: Boolean, meaning :: Boolean }
  -- これまでに単語を見せた回数。前の単語のための待ちが、後の単語を消さないようにする
  , showings :: Int
  , hint :: Maybe Hint
  -- 前に時計を進めた時刻(ミリ秒)
  , tickedAt :: Maybe Number
  -- 駒が動いている間に画面を離れたので、動き終えたら中断する
  , pauseNext :: Boolean
  -- 盤面のうち、今見えている範囲と、描いておく範囲
  , area :: Area
  , near :: Area
  -- 盤面が枠に収まらず、動かして見るか
  , wide :: Boolean
  -- まだ縮小できるか、拡大できるか
  , zoom :: { smaller :: Boolean, larger :: Boolean }
  -- この番号より前の駒は、上から落ちてくる動きを済ませている
  , settledId :: Int
  }

-- | 触れたり、時計が進んだりすると起きること。応答は UI.Play の handleAction にある。
data Action
  = Initialize
  | Receive Input
  -- 時計を進める
  | Tick
  -- 画面が見えなくなったか、また見えるようになった
  | Hidden
  | UseHint
  | Pass
  -- 好きな文字を置く遊び方: マスを選ぶ、文字を選ぶ、一覧をめくる、やめる、置く
  | PickCell Web.Event
  | PickLetter String
  | TurnKeys Int
  | StopWriting
  | Confirm
  -- 作った単語の並びを、広げるか畳む
  | ToggleWords
  | Pause
  | Open Output
  -- 指やマウスを押す、動かす、離す。途切れたら Cancel
  | Press Web.Event
  | Move Web.Event
  | Release Web.Event
  | Cancel
  -- 見えている範囲が変わった
  | Look
  -- 画面の大きさが変わったか、書体を読み終えた
  | Refit
  -- 矢印のボタンで盤面を動かす。右と下が正
  | Pan Int Int
  -- 盤面を拡大する。false なら縮小
  | Zoom Boolean
  -- 中断と終わりの画面のボタン
  | Ask Question
  | Dismiss
  | Restart
  | Quit
  | Leave

-- 指の位置とマスを対応させるため、画面上の場所を調べる要素の名前

-- | 盤面。
boardRef :: H.RefLabel
boardRef = H.RefLabel "board"

-- | 盤面をのせ、大きな盤面ではスクロールする枠。
viewRef :: H.RefLabel
viewRef = H.RefLabel "view"

-- | 意味の欄。
wordRef :: H.RefLabel
wordRef = H.RefLabel "word"

-- | 手持ちの、横に並べる数と段の数。横に収まらない分はスクロールする。
-- | 段の数は、選んであればそれに、なければ駒の数に合わせる。small は、駒を盤面より小さくして並べるか。
handLayout :: Maybe Int -> Setup -> Ui -> { columns :: Int, rows :: Int, small :: Boolean }
handLayout chosen { settings, tiles } ui = { columns, rows, small: rows > 1 || columns > ui.handColumns }
  where
  count = case settings.place.hand of
    Drawn n -> n
    OneEach -> Array.length tiles.tiles
  rows = min count (fromMaybe (min ui.handRows (ceiling count ui.handColumns)) chosen)
  columns = ceiling count rows
  ceiling n size = (n + size - 1) / size

-- ------------------------------------------------------------------- 描画

-- | プレイ画面の全体。得点と残り、できた単語、盤面、手持ちか残りの手、ボタンを並べる。
-- | 画面での順番は、選んだ位置から style.css が order で決める。要素の順を変えると、盤面の要素が作り直され、
-- | 指の動きを受け取れなくなるため。
render :: forall slots m. State -> H.ComponentHTML Action slots m
render state =
  HH.div
    [ classes ([ "play", Config.controlName control ] <> given dealt "dealt" <> given (dealt && hand.small) "many" <> given state.wide "wide" <> given (isJust state.match) "versus" <> chosen)
    , HP.style (variables measures)
    , HE.handler (Web.EventType "pointerdown") Press
    , HE.handler (Web.EventType "pointermove") Move
    , HE.handler (Web.EventType "pointerup") Release
    , HE.handler (Web.EventType "pointercancel") (const Cancel)
    ]
    [ status state
    , only (display.counts.place /= Header) (HH.dl [ HP.id "counts", at display.counts ] (counts state))
    -- 好きな文字を置くときは、文字の一覧が選んだマスに重ならないよう、盤面を上に寄せる
    , wordView (if display.meaning.place == Auto then display.meaning { place = if free then Below else Above } else display.meaning) state
    , messageView state
    , boardView state
    , case control of
        Config.Place | free -> maybe (HH.text "") (keyboard state) (if state.phase == Idle then state.writing else Nothing)
        Config.Place -> HH.div [ HP.id "hand", at display.hand ] (map (handTile state) state.game.state.hand)
        _ -> movesView state
    , controls state
    , overlay state
    ]
  where
  { ui, setup, display } = state.input
  { control } = setup.settings
  { size } = state.game.state.board
  hand = handLayout display.hand.rows setup ui

  at :: forall r i. Part -> HP.IProp (class :: String | r) i
  at part = classes [ placeClass part ]
  -- 選んだ行の数は、選んだときだけ CSS に伝える。選んでいなければ、style.css が操作ごとに決める
  chosen = given (display.counts.place /= Header) "counted" <> given (isJust display.hand.rows) "hand-rows" <> given (isJust display.meaning.rows) "meaning-rows"
  free = Config.freeLetters setup.settings
  dealt = control == Config.Place && not free

  -- 駒の大きさや動きの時間は、CSS の変数で style.css に渡す
  measures =
    [ Tuple "columns" (show size.columns)
    , Tuple "rows" (show size.rows)
    -- 縦に収める段の数。置く操作では、手持ちの段が加わる
    , Tuple "stack" (show (if dealt && not hand.small then size.rows + 1 else size.rows))
    , Tuple "hand" (show hand.columns)
    , Tuple "hand-rows" (show hand.rows)
    , Tuple "score-rows" (show (fromMaybe 1 display.score.rows))
    , Tuple "meaning-rows" (show (fromMaybe 1 display.meaning.rows))
    , Tuple "min-tile" (show ui.minTilePx <> "px")
    , Tuple "max-tile" (show ui.maxTilePx <> "px")
    , Tuple "vanish" (show ui.vanishMs <> "ms")
    , Tuple "fall" (show ui.fallMs <> "ms")
    , Tuple "shake" (show ui.shakeMs <> "ms")
    ]

-- | 画面の上の段。得点表の下に、最高点、残り時間、作った単語の数、残りの補充を1行で並べる。
-- | 1人のプレイも、参加者が「あなた」だけの対戦と見なして、同じ得点表で見せる。
status :: forall slots m. State -> H.ComponentHTML Action slots m
status state@{ input: { text, best, display }, game: { state: game }, match } =
  HH.header_
    [ scoreboard text (maybe [ { name: text.you, score: game.score, now: true } ] standings match)
    , HH.dl_ $
        -- 最高点は1人の記録なので、対戦では出さない
        [ case match, best of
            Nothing, Just points -> HH.dd [ HP.id "best" ] [ HH.text (fill text.best [ Tuple "points" (show points) ]) ]
            _, _ -> HH.text ""
        , case match >>= _.turnLeftMs of
            Just left -> HH.dd [ HP.id "turn-time" ] [ HH.text (turnLeftText text left) ]
            Nothing -> HH.text ""
        , case game.timeLeftMs of
            Just left -> HH.dd [ HP.id "time" ] [ HH.text (clockText text left) ]
            Nothing -> HH.text ""
        ] <> if display.counts.place == Header then counts state else []
    ]

-- | 作った単語の数と、残りの補充。得点の段か、選んだ位置に出す。
counts :: forall slots m. State -> Array (H.ComponentHTML Action slots m)
counts { input: { text, setup: { settings } }, game: { state: game }, movesLeft } =
  [ HH.dd [ HP.id "word-count" ] [ HH.text (counted text.wordCount (Array.length game.made)) ]
  , HH.dd [ HP.id "refill" ] [ HH.text supplyText ]
  ]
  where
  -- 好きな文字を置くときは、補充の数ではなく、あと何個置けるかを出す
  supplyText
    | not (Config.refills settings) = ""
    | Config.freeLetters settings = counted text.placesLeft movesLeft
    | otherwise = case game.supply.remaining of
        Limited n -> counted text.refillLeft n
        Unlimited -> text.refillUnlimited

-- | 盤面の下の、残りの手の数。盤面が枠に収まらなければ、動かすための矢印のボタンで挟む。
-- | 1本の指を駒に使う、なぞる操作と「隣と入替え」だけで出す。
movesView :: forall slots m. State -> H.ComponentHTML Action slots m
movesView { input: { text, setup }, game: { state: game }, movesLeft, wide } =
  HH.div [ HP.id "left" ]
    [ arrow "left" text.panLeft "←" (Pan (-1) 0)
    , arrow "up" text.panUp "↑" (Pan 0 (-1))
    , HH.p_ [ HH.text leftText ]
    , arrow "down" text.panDown "↓" (Pan 0 1)
    , arrow "right" text.panRight "→" (Pan 1 0)
    ]
  where
  arrow name label sign action = only wide
    (HH.button [ HP.id ("pan-" <> name), classes [ "pan" ], attr "aria-label" label, HE.onClick (const action) ] [ HH.text sign ])

  -- 知らない単語だけが残ったときにやめやすいよう、補充が尽きたら残りを示す
  leftText = case setup.settings.control of
    _ | game.supply.remaining /= Limited 0 && Config.refills setup.settings -> ""
    Config.Trace -> upToLimit text.wordsLeft text.wordsLeftMany
    Config.Swap -> upToLimit text.swapsLeft text.swapsLeftMany
    Config.Place -> ""
  -- countLimit より多いときは、正確な数を数えていない
  upToLimit exact many
    | movesLeft > setup.rules.countLimit = counted many setup.rules.countLimit
    | otherwise = counted exact movesLeft

-- | 画面の下のボタン。縮小、ヒント、パス(パスのある対戦だけ)、中断、拡大。
controls :: forall slots m. State -> H.ComponentHTML Action slots m
controls { input: { text }, game: { state: { hintsLeft } }, phase, hint, match, zoom } =
  HH.footer_
    [ zoomButton "zoom-out" text.zoomOut "－" false zoom.smaller
    , HH.button [ HP.id "hint", classes (given noHints "spent"), HP.disabled (phase /= Idle || isJust hint || noHints), HE.onClick (const UseHint) ]
        [ HH.text hintLabel ]
    , only (maybe false _.versus.passing match) (HH.button [ HP.id "pass", HP.disabled (phase /= Idle), HE.onClick (const Pass) ] [ HH.text text.pass ])
    , HH.button [ HP.id "pause", HP.disabled (phase /= Idle && phase /= Thinking), HE.onClick (const Pause) ] [ HH.text text.pause ]
    , zoomButton "zoom-in" text.zoomIn "＋" true zoom.larger
    ]
  where
  -- 押せなくなってもキーボードで選んだままにするため、disabled は使わない
  zoomButton name label sign larger able =
    HH.button [ HP.id name, classes ([ "pan" ] <> given (not able) "spent"), attr "aria-label" label, attr "aria-disabled" (show (not able)), HE.onClick (const (Zoom larger)) ]
      [ HH.text sign ]
  noHints = hintsLeft == Limited 0
  hintLabel = case hintsLeft of
    Limited count -> counted text.hint count
    Unlimited -> text.hintUnlimited

-- | プレイ画面に重ねるもの。中断のメニュー、確認、結果。
overlay :: forall slots m. State -> H.ComponentHTML Action slots m
overlay state = case state.phase of
  Paused -> dialog true
    [ HH.h2_ [ HH.text text.menuHeading ]
    , HH.div [ classes [ "menu" ] ]
        [ button "back" Dismiss text.backToPlay
        , button "quit" (Ask AskQuit) text.quit
        , button "restart" (Ask AskRestart) text.restart
        , button "how-to" (Open OpenHowTo) text.howTo
        , button "prefs" (Open OpenPrefs) text.prefs
        , button "to-title" (Open ToTitle) text.toTitle
        ]
    ]
  Asking AskRestart -> dialog true (question text text.confirmRestart Restart Pause)
  Asking AskQuit -> dialog true (question text (if isJust state.match then text.confirmQuitVersus else text.confirmQuit) Quit Pause)
  Over end -> dialog false (maybe (resultPanel state end) (rankingPanel state end) state.match)
  _ -> HH.text ""
  where
  { text } = state.input

-- | 選んだ位置を style.css に伝えるクラス。
placeClass :: Part -> String
placeClass { place } = "at-" <> placeName place

-- | 得点表の1人分。now は、今が番の人か。
type Standing = { name :: String, score :: Int, now :: Boolean }

-- | 対戦の参加者を、得点表に出す形に直す。
standings :: Match -> Array Standing
standings { players, turn } = players # Array.mapWithIndex \index { name, score } -> { name, score, now: index == turn }

-- | 参加者の名前と得点を横に並べた得点表。1人のプレイと対戦の両方で使い、番の人を目立たせる。
-- | id の score は番の人の得点に付け、画面のテストで使う。
scoreboard :: forall slots m. Text -> Array Standing -> H.ComponentHTML Action slots m
scoreboard text = HH.ol [ HP.id "players" ] <<< map \{ name, score, now } ->
  HH.li (if now then [ classes [ "now" ], attr "aria-current" "true" ] else [])
    [ HH.span_ [ HH.text name ], HH.b (if now then [ HP.id "score" ] else []) [ HH.text (scoreText text score) ] ]

-- | 盤面の上のひとこと。1手で作った単語は、いくつあっても略さずにすべて並べる。
-- | 2語以上できたときは、1行に収まらない分を盤面に重ねて広げる。
-- | 場所は選んだ行の分のままなので、広げても盤面は動かない。表示時間が過ぎたら、単語だけを消す。
messageView :: forall slots m. State -> H.ComponentHTML Action slots m
messageView { input: { text, display }, message, unfolded, faded } =
  HH.div [ HP.id "message", attr "role" "status", classes ([ placeClass display.score ] <> given many "many" <> given (many && unfolded) "unfolded" <> given (display.score.rows > Just 1) "lined") ]
    [ HH.div_
        [ only (not (Array.null made)) (HH.p ([ classes [ "made" ] ] <> if many then [ HE.onClick (const ToggleWords) ] else []) (Array.intersperse (HH.text " ") (map wordMade made)))
        , only (note /= "") (HH.p_ [ HH.text note ])
        ]
    ]
  where
  { note } = message
  made = if faded.score then [] else message.made
  many = Array.length made > 1
  -- 単語と得点が行の終わりで分かれないよう、1語ずつ囲む
  wordMade one = HH.span_ [ HH.text (wordText text one) ]

-- | つないでいる途中の文字か、作った単語の意味。同じ欄を使い分けて、盤面の場所を減らさない。
-- | 収まらない意味は、page の分だけを見せる。意味の表示時間が過ぎても、欄は残す。盤面が動かないようにするため。
wordView :: forall slots m. Part -> State -> H.ComponentHTML Action slots m
wordView part state =
  -- 鍵を変えて要素を作り直し、新しい意味をいつも先頭から見せる。行の数が変わったときも、収め直す
  HK.div [ HP.id "word", HP.ref wordRef, classes [ placeClass part ] ]
    [ if spelled /= "" then Tuple "spelled" (HH.p [ classes [ "spelled" ] ] [ HH.text spelled ])
      else Tuple (joinWith " " (state.explained <> [ show state.page, show state.input.display.meaning.rows ]))
        (HH.div [ classes [ "meaning" ], HP.tabIndex 0 ] (map (lineView state.input) meaning))
    ]
  where
  { text } = state.input
  spelled = joinWith "" (Array.mapMaybe (map _.letter <<< tileAt state.game.state.board) (selected state))
  meaning
    | state.faded.meaning = []
    | Array.null state.explained = [ { head: "", body: text.meaningOpening, tail: "" } ]
    | otherwise = fromMaybe [] (state.pages !! state.page)

-- | 意味の1つ。簡素な説明は、画面の幅に合わせて1行か2行に収める。
lineView :: forall slots m. Input -> Line -> H.ComponentHTML Action slots m
lineView { brief, ui } line = HH.p_ [ if brief then briefLine ui line else HH.text (lineText line) ]

-- | 単語の意味のすべての行。
meaningLines :: Input -> Array String -> Array Line
meaningLines { text, glossary } words = Array.nub (words >>= explanation text glossary)

-- | 盤面と、それをのせる枠。盤面が画面より大きいときは、枠の中で動かして見る。
boardView :: forall slots m. State -> H.ComponentHTML Action slots m
boardView state =
  HH.div [ HP.id "view", HP.ref viewRef, HE.handler (Web.EventType "scroll") (const Look) ] [ board state ]

-- | 盤面。下から、マス、駒、つないだ線、ヒントの印、置く前の文字を重ねる。
-- | 64×64 なら4096マスあるので、マスと駒は見えている範囲の近くだけを描く。
board :: forall slots m. State -> H.ComponentHTML Action slots m
board state =
  HH.div
    [ HP.id "board"
    , HP.ref boardRef
    -- 押した指を離した所に一覧が開いても、そのまま文字を選ばないよう、離し終えてから開く
    , HE.handler (Web.EventType "click") PickCell
    , classes (given isShaking "shaking" <> given isWhole "whole")
    ]
    [ cellLayer { board: tiles, near, marks }
    , tileLayer
        { board: tiles
        , near
        , chosen: path <> Array.fromFoldable state.gesture.pressed
        , hinted: maybe [] _.cells state.hint
        , cleared
        , joined
        , keep
        , settledId: state.settledId
        , designs
        , designShift
        }
    , line
    , HH.div_ target
    , HH.div_ draft
    ]
  where
  { input: { designs, ui: { designShift }, setup: { settings: { control, keep } } }, game: { state: { board: tiles, joined, marks } }, near } = state
  { size } = tiles
  path = selected state

  isWhole = Array.null tiles.missing
  isShaking = case state.phase of
    Shaking _ -> true
    _ -> false
  cleared = case state.phase of
    Vanishing ids -> ids
    _ -> []

  -- つないだ順が、色だけに頼らず分かるようにする
  line = case control of
    Config.Trace | Array.length path > 1 -> svg "svg"
      [ attr "viewBox" ("0 0 " <> show size.columns <> " " <> show size.rows), HP.id "line" ]
      [ svg "polyline" [ attr "points" (joinWith " " (map centre path)) ] [] ]
    _ -> HH.text ""
  svg name = HH.elementNS (HH.Namespace "http://www.w3.org/2000/svg") (HH.ElemName name)
  centre { column, row } = show (Int.toNumber column + 0.5) <> "," <> show (Int.toNumber (size.rows - row) - 0.5)

  -- 置く操作のヒントは空きマスを指すので、駒とは別に印を付ける
  target = case control, state.hint of
    Config.Place, Just { cells } -> map mark cells
    _, _ -> []
  mark pos = HH.div [ classes [ "target" ], HP.style (position pos) ] []

  -- 置く前に、選んだ文字を仮に見せる
  draft = case state.writing of
    Just { pos, letter } ->
      [ HH.div [ classes [ "tile", "draft" ], HP.style (position pos) ]
          [ HH.span_ [ HH.text (fromMaybe "" letter) ] ]
      ]
    Nothing -> []

-- | 線でつなぎ、色を変えて見せるマス。
selected :: State -> Array Pos
selected state = case state.phase of
  Shaking path -> path
  _ -> state.gesture.selection

-- | 手持ちの駒。押したまま動かしている間は、手持ちの列から離れて指に付いてくる。
handTile :: forall slots m. State -> Tile -> H.ComponentHTML Action slots m
handTile state { id, letter } =
  HH.div
    [ classes ([ "hand-tile" ] <> given hidden "hidden" <> given isHeld "selected" <> given (isJust dragged) "dragged" <> given ((state.hint >>= _.tile) == Just id) "hinted")
    , HP.style (face { designs: state.input.designs, designShift: state.input.ui.designShift } id <> maybe "" follow dragged)
    , attr "data-id" (show id)
    ]
    [ HH.span_ [ HH.text (if hidden then "" else letter) ] ]
  where
  -- CPU の手持ちは、置く駒のほかは見せない
  hidden = isJust (state.match >>= current >>= _.cpu) && not isHeld
  isHeld = (_.id <$> state.held) == Just id
  dragged = if isHeld then state.held >>= _.at else Nothing
  follow point = ";left:" <> show point.x <> "px;top:" <> show point.y <> "px"

-- | 好きな文字を選ぶ一覧。選んだマスを隠さないよう、見えている範囲の下のほうのマスなら画面の上に開く。
keyboard :: forall slots m. State -> Writing -> H.ComponentHTML Action slots m
keyboard { input: { text, setup }, area, keyPage } { pos, letter } =
  HH.div [ HP.id "keys", classes (given (pos.row * 2 < area.bottom + area.top + 1) "above") ]
    ( map keyRow (maybe [] _.rows (pages !! keyPage)) <>
        [ HH.footer_
            ( Array.mapWithIndex turn pages <>
                [ button "stop-writing" StopWriting text.close
                , HH.button [ HP.id "confirm", HP.disabled (letter == Nothing), classes (given (letter == Nothing) "spent"), HE.onClick (const Confirm) ]
                    [ HH.text text.controlPlace ]
                ]
            )
        ]
    )
  where
  pages = setup.tiles.keyboard
  keyRow row = HH.div_ (map key (Config.letters row))
  key name
    | name == Config.blank = HH.i_ []
    | otherwise = HH.button [ classes ([ "key" ] <> given (letter == Just name) "chosen"), HE.onClick (const (PickLetter name)) ] [ HH.text name ]
  turn index { label } = only (index /= keyPage)
    (HH.button [ classes [ "turn" ], HE.onClick (const (TurnKeys index)) ] [ HH.text label ])

-- | 終わったときの、得点と作った単語。
resultPanel :: forall slots m. State -> End -> Array (H.ComponentHTML Action slots m)
resultPanel { input: input@{ text, setup }, game: { state: { score, made } }, newBest } end =
  [ HH.h2_ [ HH.text heading ]
  , HH.p [ HP.id "result" ] [ HH.text (scoreText text score) ]
  , only newBest (HH.p [ HP.id "new-best" ] [ HH.text text.newBest ])
  , HH.p [ classes [ "small" ] ] [ HH.text (text.usedRules <> ": " <> summary text setup.rules setup.settings) ]
  , if Array.null made then HH.p_ [ HH.text text.resultNoWords ]
    else HH.section_
      [ HH.h3_ [ HH.text text.resultWords ]
      , HH.ul_ (map (wordLine input) made)
      ]
  , HH.footer_ [ button "again" Restart text.again, button "to-title" Leave text.toTitle ]
  ]
  where
  heading = endText text end

-- | 対戦が終わったときの、勝った人、順位、それぞれが作った単語。
rankingPanel :: forall slots m. State -> End -> Match -> Array (H.ComponentHTML Action slots m)
rankingPanel { input: input@{ text, setup } } end match =
  [ HH.h2 [ HP.id "winner" ]
      [ HH.text case winners match of
          [ { name } ] -> nameText text.winner name
          _ -> text.draw
      ]
  , HH.p_ [ HH.text (endText text end) ]
  , HH.div [ HP.id "ranking" ] (map row (rank match))
  , HH.p [ classes [ "small" ] ] [ HH.text (text.usedRules <> ": " <> summary text setup.rules setup.settings) ]
  , HH.footer_ [ button "again" Restart text.again, button "to-title" Leave text.toTitle ]
  ]
  where
  -- 押すと、その人の作った単語が開く
  row { place, player: { name, score, made } } = HH.details_
    [ HH.summary_
        [ HH.span_ [ HH.text (fill text.place [ Tuple "place" (show place) ]) ]
        , HH.span_ [ HH.text name ]
        , HH.b_ [ HH.text (scoreText text score) ]
        , HH.span_ [ HH.text (counted text.wordCount (Array.length made)) ]
        ]
    , HH.ul_ (map (wordLine input) made)
    ]

-- | 終わった理由。
endText :: Text -> End -> String
endText text = case _ of
  NoMoves -> text.overHeading
  ByPlayer -> text.quitHeading
  TimeUp -> text.timeUpHeading
  Matched finish -> case finish of
    Stuck -> text.overHeading
    AllPassed -> text.allPassed
    AllLate -> text.allLate
    GoalReached -> text.goalReached
    OutOfTime -> text.timeUpHeading

-- | 作った単語の1行。得点と意味を添える。
wordLine :: forall slots m. Input -> WordMade -> H.ComponentHTML Action slots m
wordLine input@{ text, glossary } { word, points } = HH.li_
  ( [ HH.span_ [ HH.text word ], HH.span_ [ HH.text (scoreText text points) ] ]
      <> map (lineView input) (explanation text glossary word)
  )
