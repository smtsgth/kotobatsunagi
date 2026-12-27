-- | プレイ画面の、持っている値、起きる操作、見た目。
-- |
-- | 前半は型で、画面が覚えておくこと(State)と、触れると起きること(Action)を並べる。
-- | 後半の render は、State から画面を作るだけで、何も変えない。操作への応答は UI.Play にある。
module UI.Play.View
  ( Action(..)
  , End(..)
  , Held
  , Input
  , Output(..)
  , Phase(..)
  , Question(..)
  , Start(..)
  , State
  , Writing
  , boardRef
  , handRef
  , handSize
  , render
  ) where

import Prelude

import App.Load (designName)
import Core.Board (Placed, Pos, Tile, cells, placed, tileAt)
import Core.Config (Amount(..), BoardSize, Text, Ui)
import Core.Config as Config
import Core.Game (Game, Hint)
import Core.Sound (Effects)
import Core.State (Setup)
import Core.State (State) as S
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
import UI.Panel (attr, button, classes, dialog, given)
import UI.Text (clockText, counted, fill, summary)
import Web.Event.Event (Event, EventType(..)) as Web

-- --------------------------------------------------------------------- 型

-- | 親(UI.App)から受け取るもの。volume は効果音の大きさで 0 なら鳴らさない。
-- | designs は駒の柄の数、best はこの設定での最高点。
type Input =
  { setup :: Setup
  , text :: Text
  , ui :: Ui
  , start :: Start
  , effects :: Effects
  , volume :: Number
  , designs :: Int
  , best :: Maybe Int
  }

-- | 乱数の種から新しく始めるか、保存してある状態から続けるか。
data Start = New Int | Resume S.State

-- | 親に伝えること。Progress は状態が変わるたび、Ended は終わったときに1度だけ送る。
-- | 保存と、上に重ねる画面は、呼び出した側が受け持つ。
data Output
  = Progress S.State
  | Ended S.State
  | OpenHowTo
  | OpenPrefs
  | ToTitle

-- | Idle 以外の間は、駒の操作を受け付けない。
data Phase
  = Idle
  -- | 駒が動いている間
  | Moving
  -- | 作れなかった経路を震わせている間
  | Shaking (Array Pos)
  -- | 番号の駒が消えている間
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
data End = NoMoves | ByPlayer | TimeUp

derive instance Eq End

-- | 手持ちから選んだ駒。at は、押したまま動かしている間の指の位置。
type Held = { id :: Int, at :: Maybe Point }

-- | 好きな文字を置くマスと、確定する前の文字。
type Writing = { pos :: Pos, letter :: Maybe String }

type State =
  { input :: Input
  -- 最高点を更新したか。結果の画面で使う
  , newBest :: Boolean
  , game :: Game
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
  , message :: String
  , hint :: Maybe Hint
  -- 前に時計を進めた時刻(ミリ秒)
  , tickedAt :: Maybe Number
  -- 駒が動いている間に画面を離れたので、動き終えたら中断する
  , pauseNext :: Boolean
  }

data Action
  = Initialize
  | Receive Input
  -- 時計を進める
  | Tick
  -- 画面が見えなくなったか、また見えるようになった
  | Hidden
  | UseHint
  -- 好きな文字を置く遊び方: マスを選ぶ、文字を選ぶ、一覧をめくる、やめる、置く
  | PickCell Web.Event
  | PickLetter String
  | TurnKeys Int
  | StopWriting
  | Confirm
  | Pause
  | Open Output
  -- 指やマウスを押す、動かす、離す。途切れたら Cancel
  | Press Web.Event
  | Move Web.Event
  | Release Web.Event
  | Cancel
  -- 中断と終わりの画面のボタン
  | Ask Question
  | Dismiss
  | Restart
  | Quit
  | Leave

-- 指の位置とマスを対応させるため、画面上の場所を調べる要素の名前

boardRef :: H.RefLabel
boardRef = H.RefLabel "board"

handRef :: H.RefLabel
handRef = H.RefLabel "hand"

-- | 手持ちは、横1段の盤面とみなして場所を調べる。
handSize :: Setup -> BoardSize
handSize setup = { columns: setup.rules.modes.place.handSize, rows: 1 }

-- ------------------------------------------------------------------- 描画

render :: forall slots m. State -> H.ComponentHTML Action slots m
render state =
  HH.div
    [ classes [ "play", Config.controlName control ]
    , HP.style variables
    , HE.handler (Web.EventType "pointerdown") Press
    , HE.handler (Web.EventType "pointermove") Move
    , HE.handler (Web.EventType "pointerup") Release
    , HE.handler (Web.EventType "pointercancel") (const Cancel)
    ]
    [ HH.header_
        [ HH.div_
            [ HH.p [ HP.id "score" ] [ HH.text (scoreText game.score) ]
            , HH.p [ HP.id "best" ] [ HH.text (maybe "" (\points -> fill text.best [ Tuple "points" (show points) ]) best) ]
            ]
        , HH.dl_
            [ case game.timeLeftMs of
                Just left -> HH.dd [ HP.id "time" ] [ HH.text (clockText text left) ]
                Nothing -> HH.text ""
            , HH.dd_ [ HH.text (counted text.wordCount (Array.length game.made)) ]
            , HH.dd [ HP.id "refill" ] [ HH.text supplyText ]
            ]
        ]
    -- 置く操作では文字を選ばないので、場所を手持ちに回す
    , if control == Config.Place then HH.text ""
      else HH.div [ HP.id "word" ] [ HH.text (joinWith "" (lettersOf selection)) ]
    , HH.p [ HP.id "message", attr "role" "status" ] [ HH.text state.message ]
    , HH.div
        [ HP.id "board"
        , HP.ref boardRef
        -- 押した指を離した所に一覧が開いても、そのまま文字を選ばないよう、離し終えてから開く
        , HE.handler (Web.EventType "click") PickCell
        , classes (given isShaking "shaking" <> given isWhole "whole")
        ]
        [ HH.div [ HP.id "cells" ] (map (\pos -> HH.div [ classes [ "cell" ], HP.style (position pos) ] []) (cells game.board))
        , HK.div [ HP.id "tiles" ] (map tile (Array.sortWith _.tile.id (placed game.board)))
        , line
        , HH.div_ target
        , HH.div_ draft
        ]
    , case control of
        Config.Place | free -> keys
        Config.Place -> HH.div [ HP.id "hand", HP.ref handRef ] (map handTile game.hand)
        _ -> HH.p [ HP.id "left" ] [ HH.text leftText ]
    , HH.footer_
        [ HH.button [ HP.id "hint", classes (given noHints "spent"), HP.disabled (state.phase /= Idle || isJust state.hint || noHints), HE.onClick (const UseHint) ]
            [ HH.text hintLabel ]
        , HH.button [ HP.id "pause", HP.disabled (state.phase /= Idle), HE.onClick (const Pause) ] [ HH.text text.pause ]
        ]
    , case state.phase of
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
        Asking question -> dialog true
          [ HH.p_ [ HH.text (questionText question) ]
          , HH.footer_
              [ button "yes" (answer question) text.yes
              , button "no" Pause text.no
              ]
          ]
        Over end -> dialog false (result end)
        _ -> HH.text ""
    ]
  where
  { text, ui, setup, best, designs } = state.input
  control = setup.settings.control
  game = state.game.state
  size = game.board.size
  hand = handSize setup
  free = Config.freeLetters setup.settings

  scoreText points = fill text.score [ Tuple "points" (show points) ]

  noHints = game.hintsLeft == Limited 0
  hintLabel = case game.hintsLeft of
    Limited count -> counted text.hint count
    Unlimited -> text.hintUnlimited

  -- つないだ順が、色だけに頼らず分かるようにする
  line = case control of
    Config.Trace | Array.length selection > 1 -> svg "svg"
      [ attr "viewBox" ("0 0 " <> show size.columns <> " " <> show size.rows), HP.id "line" ]
      [ svg "polyline" [ attr "points" (joinWith " " (map centre selection)) ] [] ]
    _ -> HH.text ""
  svg name = HH.elementNS (HH.Namespace "http://www.w3.org/2000/svg") (HH.ElemName name)
  centre { column, row } = show (Int.toNumber column + 0.5) <> "," <> show (Int.toNumber (size.rows - row) - 0.5)

  questionText = case _ of
    AskRestart -> text.confirmRestart
    AskQuit -> text.confirmQuit

  answer = case _ of
    AskRestart -> Restart
    AskQuit -> Quit

  result end =
    [ HH.h2_ [ HH.text (heading end) ]
    , HH.p [ HP.id "result" ] [ HH.text (scoreText game.score) ]
    , if state.newBest then HH.p [ HP.id "new-best" ] [ HH.text text.newBest ] else HH.text ""
    , HH.p [ classes [ "small" ] ] [ HH.text (text.usedRules <> ": " <> summary text setup.rules setup.settings) ]
    , if Array.null game.made then HH.p_ [ HH.text text.resultNoWords ]
      else HH.section_
        [ HH.h3_ [ HH.text text.resultWords ]
        , HH.ul_ (map (\made -> HH.li_ [ HH.span_ [ HH.text made.word ], HH.span_ [ HH.text (scoreText made.points) ] ]) game.made)
        ]
    , HH.footer_
        [ button "again" Restart text.again
        , button "to-title" Leave text.toTitle
        ]
    ]

  heading = case _ of
    NoMoves -> text.overHeading
    ByPlayer -> text.quitHeading
    TimeUp -> text.timeUpHeading

  isWhole = Array.length (cells game.board) == size.columns * size.rows
  isShaking = case state.phase of
    Shaking _ -> true
    _ -> false

  selection = case state.phase of
    Shaking path -> path
    _ -> state.gesture.selection

  lettersOf = Array.mapMaybe (map _.letter <<< tileAt game.board)

  supplyText =
    if free then counted text.placesLeft state.movesLeft
    else case game.supply.remaining of
      Limited n -> counted text.refillLeft n
      Unlimited -> text.refillUnlimited

  -- 知らない単語だけが残ったときにやめやすいよう、補充が尽きたら残りを示す
  leftText = case game.supply.remaining, control of
    Limited 0, Config.Trace -> counted text.wordsLeft state.movesLeft
    Limited 0, Config.Swap -> counted text.swapsLeft state.movesLeft
    _, _ -> ""

  -- 駒の大きさや動きの時間は、CSS の変数で style.css に渡す
  variables = joinWith ";"
    [ "--columns:" <> show size.columns
    , "--rows:" <> show size.rows
    -- 縦に収める段の数。置く操作では、手持ちの段が加わる
    , "--stack:" <> show (if control == Config.Place && not free then size.rows + 1 else size.rows)
    , "--hand:" <> show hand.columns
    , "--min-tile:" <> show ui.minTilePx <> "px"
    , "--max-tile:" <> show ui.maxTilePx <> "px"
    , "--vanish:" <> show ui.vanishMs <> "ms"
    , "--fall:" <> show ui.fallMs <> "ms"
    , "--shake:" <> show ui.shakeMs <> "ms"
    ]

  -- マスの場所。画面上の位置への計算は style.css でする
  position pos = "--column:" <> show pos.column <> ";--row:" <> show pos.row

  -- 柄を取り混ぜるときに、この駒に使う柄。同じ列に同じ柄が並ばないよう、ひと回りごとにずらす
  -- 2 は、柄が5種類、列が5つのときに市松のように散らばるずらし方
  face id = "--own-face:var(--" <> designName ((id + id / designs * 2) `mod` designs) <> ")"

  -- 番号を鍵にして同じ駒の要素を使い回すと、場所が変わったときに CSS で滑らかに動く
  tile :: Placed -> Tuple String (H.ComponentHTML Action slots m)
  tile { tile: { id, letter }, pos } = Tuple (show id) $
    HH.div
      [ classes ([ "tile" ] <> given selected "selected" <> given vanishing "vanishing" <> given hinted "hinted")
      , HP.style (position pos <> ";" <> face id)
      , attr "data-column" (show pos.column)
      , attr "data-row" (show pos.row)
      ]
      [ HH.span_ [ HH.text letter ] ]
    where
    selected = Array.elem pos selection || state.gesture.pressed == Just pos
    vanishing = case state.phase of
      Vanishing ids -> Array.elem id ids
      _ -> false
    hinted = maybe false (Array.elem pos <<< _.cells) state.hint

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

  -- 選んだマスを隠さないよう、下のほうのマスなら画面の上に開く
  keys = case state.writing of
    Nothing -> HH.text ""
    Just { pos, letter } ->
      HH.div [ HP.id "keys", classes (given (pos.row * 2 < size.rows) "above") ]
        ( map keyRow (maybe [] _.rows (setup.tiles.keyboard !! state.keyPage)) <>
            [ HH.footer_
                ( Array.mapWithIndex turn setup.tiles.keyboard <>
                    [ button "stop-writing" StopWriting text.close
                    , HH.button [ HP.id "confirm", HP.disabled (letter == Nothing), classes (given (letter == Nothing) "spent"), HE.onClick (const Confirm) ]
                        [ HH.text text.controlPlace ]
                    ]
                )
            ]
        )
      where
      keyRow row = HH.div_ (map key (Config.letters row))
      key name
        | name == Config.blank = HH.i_ []
        | otherwise = HH.button [ classes ([ "key" ] <> given (letter == Just name) "chosen"), HE.onClick (const (PickLetter name)) ] [ HH.text name ]
      turn index { label }
        | index == state.keyPage = HH.text ""
        | otherwise = HH.button [ classes [ "turn" ], HE.onClick (const (TurnKeys index)) ] [ HH.text label ]

  -- 押したまま動かしている間は、手持ちの列から離れて指に付いてくる
  handTile :: Tile -> H.ComponentHTML Action slots m
  handTile { id, letter } =
    HH.div
      [ classes ([ "hand-tile" ] <> given isHeld "selected" <> given ((state.hint >>= _.tile) == Just id) "hinted")
      , HP.style (face id <> maybe "" follow dragged)
      ]
      [ HH.span_ [ HH.text letter ] ]
    where
    isHeld = (_.id <$> state.held) == Just id
    dragged = if isHeld then state.held >>= _.at else Nothing
    follow point = ";position:fixed;pointer-events:none;z-index:1;left:" <> show point.x <> "px;top:" <> show point.y
      <> "px;transform:translate(-50%,-50%)"

