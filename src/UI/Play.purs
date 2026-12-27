-- | プレイ画面と、終わった後の結果。
-- |
-- | 遊びの決まりは Core.Game が、指の動きの解釈は UI.Gesture が受け持ち、ここではその2つを
-- | つないで、駒の動き、時計、効果音の順番を決める。
-- |
-- | 流れ: 指の動き(Press、Move、Release)→ 1手(Move)→ play → 起きたこと(Event)を
-- | 順に見せる → conclude で、続けるか終わるかを決める。
-- |
-- | このファイルは、型、描画(render)、操作への応答(handleAction)、1手の進行(play 以下)の順に並ぶ。
module UI.Play
  ( Input
  , Output(..)
  , Start(..)
  , component
  ) where

import Prelude

import Core.Board (Placed, Pos, Tile, cells, gaps, placed, tileAt)
import Core.Config (Amount(..), BoardSize, Text, Ui)
import Core.Config as Config
import Core.Game (Game, Hint, Move(..))
import Core.Game as Game
import Core.Mode.Swap (swapped)
import Core.Sound (Effects, Score)
import Core.State (Event(..), Rejection(..), Setup)
import Core.State (State) as S
import Control.Monad.Rec.Class (forever)
import Data.Array ((!!))
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl, for_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String (joinWith)
import Data.String.CodeUnits (singleton, toCharArray)
import Data.DateTime.Instant (unInstant)
import Data.Time.Duration (Milliseconds(..))
import Data.Tuple (Tuple(..))
import Effect.Aff (delay)
import Effect.Aff.Class (class MonadAff)
import Effect.Now (now)
import Effect.Random (randomInt)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Elements.Keyed as HK
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.Query.Event (eventListener)
import UI.Browser (isHidden, playEffect)
import UI.Gesture (Box, Gesture, Point, cellAt, cellsBetween)
import UI.Gesture as Gesture
import UI.Panel (attr, button, classes, dialog)
import UI.Text (clockText, fill, rejectionText, summary)
import Web.DOM.Element (getBoundingClientRect)
import Web.Event.Event (Event, EventType(..)) as Web
import Web.HTML (window)
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.Window as Window
import Web.HTML.HTMLElement as HTMLElement
import Web.UIEvent.MouseEvent as MouseEvent

-- --------------------------------------------------------------------- 型

-- | 親(UI.App)から受け取るもの。volume は効果音の大きさで 0 なら鳴らさない。
-- | designs は駒の柄の数、best はこの設定での最高点。
type Input = { setup :: Setup, text :: Text, ui :: Ui, start :: Start, effects :: Effects, volume :: Number, designs :: Int, best :: Maybe Int }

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
  { setup :: Setup
  , text :: Text
  , ui :: Ui
  , effects :: Effects
  -- 効果音の大きさ。0なら鳴らさない
  , volume :: Number
  -- 駒の柄の数
  , designs :: Int
  , best :: Maybe Int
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

component :: forall query m. MonadAff m => H.Component query Input Output m
component = H.mkComponent
  { initialState
  , render
  , eval: H.mkEval H.defaultEval { handleAction = handleAction, initialize = Just Initialize, receive = Just <<< Receive }
  }

initialState :: Input -> State
initialState { setup, text, ui, start, effects, volume, designs, best } =
  { setup
  , text
  , ui
  , effects
  , volume
  , designs
  , best
  , newBest: false
  , game
  , movesLeft
  , gesture: Gesture.idle
  , held: Nothing
  , writing: Nothing
  , keyPage: 0
  , lastPoint: Nothing
  , phase: next game movesLeft
  , message: case setup.settings.control of
      Config.Trace -> text.hintTrace
      Config.Swap -> text.hintSwap
      Config.Place
        | Config.freeLetters setup.settings -> text.hintWrite
        | otherwise -> text.hintPlace
  , hint: Nothing
  , tickedAt: Nothing
  , pauseNext: false
  }
  where
  game = case start of
    New seed -> Game.start setup seed
    Resume state -> { setup, state }
  movesLeft = Game.movesLeft game

-- | 1手が済んだときに、続けられるか、終わりか。
next :: Game -> Int -> Phase
next game movesLeft
  | Game.timeUp game = Over TimeUp
  | movesLeft == 0 = Over NoMoves
  | otherwise = Idle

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
            , HH.p [ HP.id "best" ] [ HH.text (maybe "" (\points -> fill text.best [ Tuple "points" (show points) ]) state.best) ]
            ]
        , HH.dl_
            [ case game.timeLeftMs of
                Just left -> HH.dd [ HP.id "time" ] [ HH.text (clockText text left) ]
                Nothing -> HH.text ""
            , HH.dd_ [ HH.text (fill text.wordCount [ Tuple "count" (show (Array.length game.made)) ]) ]
            , HH.dd [ HP.id "refill" ] [ HH.text supplyText ]
            ]
        ]
    -- 置く操作では文字を選ばないので、場所を手持ちに回す
    , if control == Config.Place then HH.text ""
      else HH.div [ HP.id "word" ] [ HH.text (joinWith "" (letters selection)) ]
    , HH.p [ HP.id "message", attr "role" "status" ] [ HH.text state.message ]
    , HH.div
        [ HP.id "board"
        , HP.ref boardRef
        -- 押した指を離した所に一覧が開いても、そのまま文字を選ばないよう、離し終えてから開く
        , HE.handler (Web.EventType "click") PickCell
        , classes (((if isShaking then [ "shaking" ] else []) <> if isWhole then [ "whole" ] else []))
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
        [ HH.button [ HP.id "hint", classes (if game.hintsLeft == Limited 0 then [ "spent" ] else []), HP.disabled (state.phase /= Idle || isJust state.hint || game.hintsLeft == Limited 0), HE.onClick (const UseHint) ]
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
  { text, ui, setup } = state
  control = setup.settings.control
  game = state.game.state
  size = game.board.size
  hand = handSize setup
  free = Config.freeLetters setup.settings

  scoreText points = fill text.score [ Tuple "points" (show points) ]

  hintLabel = case game.hintsLeft of
    Limited count -> fill text.hint [ Tuple "count" (show count) ]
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

  letters = Array.mapMaybe (map _.letter <<< tileAt game.board)

  supplyText =
    if free then fill text.placesLeft [ Tuple "count" (show state.movesLeft) ]
    else case game.supply.remaining of
      Limited n -> fill text.refillLeft [ Tuple "count" (show n) ]
      Unlimited -> text.refillUnlimited

  -- 知らない単語だけが残ったときにやめやすいよう、補充が尽きたら残りを示す
  leftText = case game.supply.remaining, control of
    Limited 0, Config.Trace -> fill text.wordsLeft [ Tuple "count" (show state.movesLeft) ]
    Limited 0, Config.Swap -> fill text.swapsLeft [ Tuple "count" (show state.movesLeft) ]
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
  face id = "--own-face:var(--design-" <> show ((id + id / state.designs * 2) `mod` state.designs) <> ")"

  -- 番号を鍵にして同じ駒の要素を使い回すと、場所が変わったときに CSS で滑らかに動く
  tile :: Placed -> Tuple String (H.ComponentHTML Action slots m)
  tile { tile: { id, letter }, pos } = Tuple (show id) $
    HH.div
      [ classes (([ "tile" ] <> selected <> vanishing <> hinted))
      , HP.style (position pos <> ";" <> face id)
      , attr "data-column" (show pos.column)
      , attr "data-row" (show pos.row)
      ]
      [ HH.span_ [ HH.text letter ] ]
    where
    selected = if Array.elem pos selection || state.gesture.pressed == Just pos then [ "selected" ] else []
    vanishing = case state.phase of
      Vanishing ids | Array.elem id ids -> [ "vanishing" ]
      _ -> []
    hinted = if (Array.elem pos <<< _.cells <$> state.hint) == Just true then [ "hinted" ] else []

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
      HH.div [ HP.id "keys", classes (if pos.row * 2 < size.rows then [ "above" ] else []) ]
        ( map keyRow (maybe [] _.rows (setup.tiles.keyboard !! state.keyPage)) <>
            [ HH.footer_
                ( Array.mapWithIndex turn setup.tiles.keyboard <>
                    [ button "stop-writing" StopWriting text.close
                    , HH.button [ HP.id "confirm", HP.disabled (letter == Nothing), classes (if letter == Nothing then [ "spent" ] else []), HE.onClick (const Confirm) ]
                        [ HH.text text.controlPlace ]
                    ]
                )
            ]
        )
      where
      keyRow row = HH.div_ (map (key <<< singleton) (toCharArray row))
      key name
        | name == "・" = HH.i_ []
        | otherwise = HH.button [ classes (if letter == Just name then [ "key", "chosen" ] else [ "key" ]), HE.onClick (const (PickLetter name)) ] [ HH.text name ]
      turn index { label }
        | index == state.keyPage = HH.text ""
        | otherwise = HH.button [ classes [ "turn" ], HE.onClick (const (TurnKeys index)) ] [ HH.text label ]

  -- 押したまま動かしている間は、手持ちの列から離れて指に付いてくる
  handTile :: Tile -> H.ComponentHTML Action slots m
  handTile { id, letter } =
    HH.div
      [ classes (([ "hand-tile" ] <> (if isHeld then [ "selected" ] else []) <> if (state.hint >>= _.tile) == Just id then [ "hinted" ] else []))
      , HP.style (face id <> maybe "" follow dragged)
      ]
      [ HH.span_ [ HH.text letter ] ]
    where
    isHeld = (_.id <$> state.held) == Just id
    dragged = if isHeld then state.held >>= _.at else Nothing
    follow point = ";position:fixed;pointer-events:none;z-index:1;left:" <> show point.x <> "px;top:" <> show point.y
      <> "px;transform:translate(-50%,-50%)"

-- ------------------------------------------------------------- 操作への応答

handleAction :: forall slots m. MonadAff m => Action -> H.HalogenM State Action slots Output m Unit
handleAction = case _ of
  Initialize -> do
    { phase, setup, ui } <- H.get
    document <- H.liftEffect (Window.document =<< window)
    void $ H.subscribe $ eventListener (Web.EventType "visibilitychange") (HTMLDocument.toEventTarget document) (const (Just Hidden))
    when (isJust setup.settings.timeLimitSeconds) $ void $ H.fork $ forever do
      wait ui.tickMs
      handleAction Tick
    case phase of
      Over end -> finish end
      _ -> do
        chime _.start
        progress

  Receive { volume, best } -> H.modify_ _ { volume = volume, best = best }

  Tick -> do
    Milliseconds at <- H.liftEffect (unInstant <$> now)
    state <- H.get
    H.modify_ _ { tickedAt = Just at }
    when (state.phase == Idle) $ for_ state.tickedAt \before -> do
      -- 端末の時計が変わっても、大きく進めたり戻したりしない
      let elapsed = clamp 0 state.ui.maxTickMs (Int.round (at - before))
      H.modify_ _ { game = Game.tick elapsed state.game }
      over <- H.gets (Game.timeUp <<< _.game)
      -- 時間が切れたとき、なぞっている途中の単語があれば、それまでを判定する
      when over do
        H.modify_ _ { gesture = Gesture.idle, held = Nothing, writing = Nothing, lastPoint = Nothing }
        let selection = state.gesture.selection
        if state.setup.settings.control == Config.Trace && Array.length selection > 1 then play (Trace selection)
        else conclude

  -- 時間のあるプレイだけ、画面を離れたら中断する
  Hidden -> do
    hidden <- H.liftEffect isHidden
    { phase, setup } <- H.get
    when (hidden && isJust setup.settings.timeLimitSeconds) $
      if phase == Idle then handleAction Pause
      else H.modify_ _ { pauseNext = true }

  UseHint -> whenIdle \{ game, text, setup } -> case Game.hint game of
    Nothing -> H.modify_ _ { message = text.hintNone }
    Just found -> do
      H.modify_ _
        { game = found.game
        , hint = Just found.hint
        , message = case setup.settings.control of
            Config.Trace -> text.hintFound
            Config.Swap -> text.hintSwapFound
            Config.Place -> case found.hint.letter of
              Just letter -> fill text.hintWriteFound [ Tuple "letter" letter ]
              Nothing -> text.hintPlaceFound
        }
      chime _.hint
      progress

  Pause -> do
    H.modify_ _ { phase = Paused, gesture = Gesture.idle, held = Nothing, writing = Nothing, lastPoint = Nothing }
    progress

  Open output -> H.raise output

  PickCell event -> whenIdle \state -> when (Config.freeLetters state.setup.settings) $ withPointer event \{ point } -> do
    cell <- boardCell state point
    let chosen = cell >>= \pos -> if Array.elem pos (gaps state.game.state.board) then Just { pos, letter: Nothing } else Nothing
    H.modify_ _ { writing = chosen }

  PickLetter letter -> whenIdle \state -> H.modify_ _ { writing = state.writing <#> _ { letter = Just letter } }
  TurnKeys index -> H.modify_ _ { keyPage = index }
  StopWriting -> H.modify_ _ { writing = Nothing }
  Confirm -> whenIdle \{ writing } -> for_ writing \{ pos, letter } -> for_ letter \chosen -> do
    H.modify_ _ { writing = Nothing, keyPage = 0 }
    play (Write chosen pos)

  Press event -> whenHolding \state -> withPointer event \pointer -> when (pointer.button == 0) do
    cell <- boardCell state pointer.point
    case state.setup.settings.control of
      Config.Place -> do
        let hand = handSize state.setup
        slot <- locate handRef (cellAt wholeCell hand <@> pointer.point)
        let
          picked = slot >>= \{ column } -> state.game.state.hand !! column
        H.modify_ _
          { held = case picked of
              Just { id } -> Just { id, at: Nothing }
              Nothing | isJust cell -> state.held
              Nothing -> Nothing
          }
      _ -> H.modify_ _ { gesture = Gesture.press (cell >>= occupied state) state.gesture }
    H.modify_ _ { lastPoint = Just pointer.point }

  Move event -> whenHolding \state -> withPointer event \pointer -> case state.lastPoint of
    Nothing -> pure unit
    Just from
      -- 画面の外でボタンを離したとき
      | pointer.buttons == 0 -> handleAction Cancel
      | otherwise -> do
          H.modify_ _ { lastPoint = Just pointer.point }
          case state.setup.settings.control of
            Config.Place -> H.modify_ _ { held = state.held <#> _ { at = Just pointer.point } }
            control -> do
              box <- locate boardRef Just
              let
                size = state.game.state.board.size
                passed = fromMaybe [] (box <#> \b -> cellsBetween state.ui size b from pointer.point)
                tiles = Array.mapMaybe (occupied state) passed
              if control == Config.Trace then
                H.modify_ _ { gesture = foldl (flip Gesture.move) state.gesture tiles }
              else do
                let
                  step outcome pos = if isJust outcome.swap then outcome else Gesture.swapMove pos outcome.gesture
                swapWith (foldl step { gesture: state.gesture, swap: Nothing } tiles)

  Release event -> whenHolding \state -> do
    H.modify_ _ { lastPoint = Nothing }
    case state.setup.settings.control of
      Config.Trace -> do
        let outcome = Gesture.release state.gesture
        H.modify_ _ { gesture = outcome.gesture }
        for_ outcome.submit \path -> play (Trace path)
      Config.Swap -> swapWith (Gesture.swapRelease state.gesture)
      Config.Place -> withPointer event \pointer -> for_ state.held \held -> do
        cell <- boardCell state pointer.point
        case cell of
          Just pos -> do
            H.modify_ _ { held = Nothing }
            play (Place held.id pos)
          -- 手持ちの上で離したら選んだまま、盤面の外まで引きずったら手持ちに戻す
          Nothing -> H.modify_ _ { held = Just held { at = Nothing } }

  Cancel -> H.modify_ \s -> s
    { gesture = Gesture.cancel s.gesture
    , held = s.held <#> _ { at = Nothing }
    , lastPoint = Nothing
    }

  Ask question -> H.modify_ _ { phase = Asking question }
  Dismiss -> H.modify_ _ { phase = Idle }
  Quit -> finish ByPlayer
  Leave -> H.raise ToTitle
  Restart -> do
    { setup, text, ui, effects, volume, designs, best, tickedAt } <- H.get
    seed <- H.liftEffect (randomInt 0 top)
    H.put ((initialState { setup, text, ui, start: New seed, effects, volume, designs, best }) { tickedAt = tickedAt })
    chime _.start
    progress
  where
  -- 好きな文字を置くときは、なぞる操作も手持ちも使わない
  whenHolding run = whenIdle \state -> when (not (Config.freeLetters state.setup.settings)) (run state)

  occupied state pos = pos <$ tileAt state.game.state.board pos

  -- なぞる操作では斜めに動きやすいよう角を避け、置く操作ではマス全体で受ける
  boardCell state point = locate boardRef (cellAt radius state.game.state.board.size <@> point)
    where
    radius = if state.setup.settings.control == Config.Place then wholeCell else state.ui.hitRadius

  -- マスの中心から角までは約0.71なので、1 ならマスのどこでも当たる
  wholeCell = 1.0

  -- 選択を進め、入れ替える2つがそろっていれば1手として試す
  swapWith { gesture, swap } = do
    H.modify_ _ { gesture = gesture }
    for_ swap \(Tuple a b) -> play (Swap a b)

-- | 駒が動いている間や中断中は、何もしない。
whenIdle :: forall slots m. (State -> H.HalogenM State Action slots Output m Unit) -> H.HalogenM State Action slots Output m Unit
whenIdle run = do
  state <- H.get
  when (state.phase == Idle) (run state)

-- | 指やマウスの出来事から、位置とボタンを取り出す。button は押したボタン(0 が主ボタン)、
-- | buttons は今押しているボタンの組(0 なら離れている)。
withPointer
  :: forall slots m
   . Web.Event
  -> ({ point :: Point, button :: Int, buttons :: Int } -> H.HalogenM State Action slots Output m Unit)
  -> H.HalogenM State Action slots Output m Unit
withPointer event run = for_ (MouseEvent.fromEvent event) \mouse -> run
  { point: { x: Int.toNumber (MouseEvent.clientX mouse), y: Int.toNumber (MouseEvent.clientY mouse) }
  , button: MouseEvent.button mouse
  , buttons: MouseEvent.buttons mouse
  }

-- | 要素の今の位置を調べて使う。
locate
  :: forall a slots m
   . MonadAff m
  => H.RefLabel
  -> (Box -> Maybe a)
  -> H.HalogenM State Action slots Output m (Maybe a)
locate label use = H.getHTMLElementRef label >>= case _ of
  Nothing -> pure Nothing
  Just element -> do
    rect <- H.liftEffect (getBoundingClientRect (HTMLElement.toElement element))
    pure (use { left: rect.left, bottom: rect.bottom, width: rect.width })

-- ------------------------------------------------------------- 1手の進行

-- | 1手を試し、起きたことを順に見せる。
-- | 見せている間は phase が Idle ではないので、次の操作は受け付けない。
play :: forall slots m. MonadAff m => Move -> H.HalogenM State Action slots Output m Unit
play move = do
  { game, setup, text, ui } <- H.get
  let
    show' state = H.modify_ _ { game = game { state = state } }
  case Game.play move game of
    Left rejection -> do
      chime _.rejected
      H.modify_ _ { message = rejectionText text setup rejection }
      case move, rejection of
        Trace path, _ -> do
          H.modify_ _ { phase = Shaking path }
          wait ui.shakeMs
        -- 入れ替わったところを見せてから戻す
        Swap a b, NoWord -> do
          H.modify_ _ { phase = Moving }
          show' game.state { board = swapped a b game.state.board }
          wait ui.moveMs
          show' game.state
          wait ui.moveMs
        _, _ -> pure unit
      conclude
    Right events -> do
      -- 動いている間に閉じられても、消した単語が残るようにする
      H.raise (Progress (Game.final events game).state)
      H.modify_ _ { hint = Nothing }
      for_ events case _ of
        Moved state -> do
          chime _.place
          H.modify_ _ { phase = Moving }
          show' state
          wait ui.moveMs
        Cleared { made, ids } -> do
          chime _.made
          H.modify_ _
            { phase = Vanishing ids
            , message = joinWith " " (made <#> \{ word, points } -> fill text.made [ Tuple "word" word, Tuple "points" (show points) ])
            }
          wait ui.vanishMs
        Settled state -> do
          H.modify_ _ { phase = Moving }
          show' state
          wait ui.fallMs
      movesLeft <- H.gets (Game.movesLeft <<< _.game)
      H.modify_ _ { movesLeft = movesLeft }
      conclude

-- | 1手が済んだ後、続けるか、終わるか、中断するかを決める。
conclude :: forall slots m. MonadAff m => H.HalogenM State Action slots Output m Unit
conclude = do
  { game, movesLeft, pauseNext } <- H.get
  H.modify_ _ { pauseNext = false }
  case next game movesLeft of
    Over end -> finish end
    _ | pauseNext -> handleAction Pause
    phase -> H.modify_ _ { phase = phase }

-- | 結果を出し、記録を残すよう親に伝える。
finish :: forall slots m. MonadAff m => End -> H.HalogenM State Action slots Output m Unit
finish end = do
  { game: { state }, best } <- H.get
  H.modify_ _ { phase = Over end, newBest = state.score > fromMaybe 0 best }
  chime _.over
  H.raise (Ended state)

-- | 途中の状態を保存するよう親に伝える。
progress :: forall slots m. H.HalogenM State Action slots Output m Unit
progress = H.gets _.game.state >>= H.raise <<< Progress

-- | 効果音を鳴らす。
chime :: forall slots m. MonadAff m => (Effects -> Score) -> H.HalogenM State Action slots Output m Unit
chime choose = do
  { effects, volume } <- H.get
  when (volume > 0.0) (H.liftEffect (playEffect volume (choose effects)))

-- | 動きを見せるために待つ。
wait :: forall slots m. MonadAff m => Int -> H.HalogenM State Action slots Output m Unit
wait ms = H.liftAff (delay (Milliseconds (Int.toNumber ms)))
