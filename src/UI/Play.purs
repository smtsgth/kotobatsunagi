-- | プレイ画面と、終わった後の結果。
-- |
-- | 遊びの決まりは Core.Game が、指の動きの解釈は UI.Gesture が、見た目は UI.Play.View が受け持つ。
-- | ここではそれらをつないで、駒の動き、時計、効果音の順番を決める。
-- |
-- | 流れ: 指の動き(Press、Move、Release)→ 1手(Move)→ play → 起きたこと(Event)を
-- | 順に見せる → conclude で、続けるか終わるかを決める。
module UI.Play
  ( module View
  , component
  ) where

import Prelude

import Control.Monad.Rec.Class (forever)
import Core.Board (Pos, tileAt, vacant)
import Core.Config as Config
import Core.Cpu (Mind, Thinking, begin, hasten, mindOf, pauseMs, step)
import Core.Dictionary (prime)
import Core.Display (inMs)
import Core.Game (Game, Move(..))
import Core.Game as Game
import Core.Match (Match, Player, Turn(..))
import Core.Match as Match
import Core.Random (Gen)
import Core.Mode.Swap (swapped)
import Core.Versus (Thought)
import Core.Sound (Effects, Score)
import Core.State (Event(..), Rejection(..), WordMade)
import Core.State (State) as S
import Data.Array as Array
import Data.DateTime.Instant (unInstant)
import Data.Either (Either(..))
import Data.Foldable (foldl, for_, traverse_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.String (joinWith)
import Data.Time.Duration (Milliseconds(..))
import Data.Traversable (for, traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff, delay)
import Effect.Aff.Class (class MonadAff)
import Effect.Class (liftEffect)
import Effect.Now (now)
import Effect.Random (randomInt)
import Halogen as H
import Halogen.Query.Event (eventListener)
import UI.Browser (arrowRoom, breathe, followFingers, followWheel, isHidden, isPrimary, letterFonts, panBy, playEffect, reveal, showStart, zoomBy, zoomable)
import UI.Meaning (fits, fitsBrief)
import UI.Gesture (Box, Point, Swapping, cellAt, cellsBetween, drawnArea, visible)
import UI.Gesture as Gesture
import UI.Pages (pack, paginate)
import UI.Play.View (Action(..), End(..), Input, Message, Output(..), Phase(..), Start(..), State, boardRef, meaningLines, render, selected, viewRef, wordRef)
import UI.Play.View (Input, Output(..), Progress, Start(..)) as View
import UI.Text (Line, foundText, lineText, nameText, openingText, rejectionText)
import Web.DOM.Element (DOMRect, Element, getBoundingClientRect)
import Web.DOM.Element as Element
import Web.DOM.ParentNode (QuerySelector(..))
import Web.Event.Event (Event, EventType(..), target) as Web
import Web.HTML (window)
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.Window as Window
import Web.UIEvent.MouseEvent as MouseEvent

-- | プレイ画面。タイトルに戻るまでの間だけある。
component :: forall query m. MonadAff m => H.Component query Input Output m
component = H.mkComponent
  { initialState
  , render
  , eval: H.mkEval H.defaultEval { handleAction = handleAction, initialize = Just Initialize, receive = Just <<< Receive }
  }

-- | 新しい盤面か、保存してある続きから始める。
initialState :: Input -> State
initialState input@{ setup, text } =
  { input
  , newBest: false
  , game: begun.game
  , match: begun.match
  , minds: []
  , pondering: Nothing
  , movesLeft
  , gesture: Gesture.idle
  , held: Nothing
  , writing: Nothing
  , keyPage: 0
  , lastPoint: Nothing
  , phase: next begun.game movesLeft
  , message: plain (openingText text setup.settings)
  , unfolded: false
  , explained: []
  , pages: []
  , page: 0
  , faded: { score: false, meaning: false }
  , showings: 0
  , hint: Nothing
  , tickedAt: Nothing
  , pauseNext: false
  -- 描いた後で測るまでの、仮の範囲
  , area: first
  , near: first
  , wide: false
  , zoom: { smaller: false, larger: false }
  , settledId: 0
  }
  where
  begun = case input.start of
    New seed Nothing -> { game: Game.start setup seed, match: Nothing }
    New seed (Just versus) -> let { game, match } = Match.start input.versus versus setup seed in { game, match: Just match }
    Resume { state, match } -> { game: { setup, state }, match }
  movesLeft = Game.movesLeft begun.game
  { size } = begun.game.state.board
  first = { left: 0, right: min input.ui.firstCells size.columns - 1, bottom: 0, top: min input.ui.firstCells size.rows - 1 }

-- | 1手が済んだときに、続けられるか、終わりか。
next :: Game -> Int -> Phase
next game movesLeft
  | Game.timeUp game = Over TimeUp
  | movesLeft == 0 = Over NoMoves
  | otherwise = Idle

-- ------------------------------------------------------------- 操作への応答

-- | 画面の状態を変え、親に知らせ、待ったり音を鳴らしたりできる処理。
type Run slots m = H.HalogenM State Action slots Output m

-- | 操作への応答。長いものは、下の「指とマウスの動き」「1手の進行」「対戦」に分けてある。
handleAction :: forall slots m. MonadAff m => Action -> Run slots m Unit
handleAction = case _ of
  Initialize -> do
    { phase, input: { ui } } <- H.get
    listen
    onView (followFingers ui)
    onView (followWheel ui)
    onView showStart
    look
    timed <- H.gets isTimed
    when timed $ void $ H.fork $ forever do
      wait ui.tickMs
      handleAction Tick
    case phase of
      Over end -> finish end
      _ -> open

  -- プレイの間に変わるのは、音量、最高点、表示の出し方だけ。表示が変われば、盤面の見える範囲も変わる
  Receive input -> do
    before <- H.get
    H.modify_ _ { input = input }
    let changed = input.display /= before.input.display
    when changed look
    -- 意味は、遊び始めた後で届くこともある
    when (changed || input.brief /= before.input.brief || meaningLines input before.explained /= meaningLines before.input before.explained) repage

  Tick -> do
    at <- H.liftEffect clock
    state <- H.get
    let
      -- 端末の時計が変わっても、大きく進めたり戻したりしない
      elapsed = maybe 0 (clamp 0 state.input.ui.maxTickMs <<< Int.round <<< (at - _)) state.tickedAt
      running = isJust state.tickedAt && (state.phase == Idle || state.phase == Thinking)
      ticked = state { tickedAt = Just at }
    if not running then H.put ticked
    else do
      let now' = ticked { game = Game.tick elapsed state.game, match = Match.tick elapsed <$> state.match }
      H.put now'
      -- 時間が切れたとき、なぞっている途中の単語があれば、それまでを判定する
      when (outOfTime now') do
        stopPondering
        H.modify_ letGo
        let selection = state.gesture.selection
        if state.phase == Idle && controlOf state == Config.Trace && Array.length selection > 1 then play (Trace selection)
        else conclude

  -- 時間のあるプレイだけ、画面を離れたら中断する
  Hidden -> do
    hidden <- H.liftEffect isHidden
    state@{ phase } <- H.get
    when (hidden && isTimed state) $
      if phase == Idle || phase == Thinking then handleAction Pause
      else H.modify_ _ { pauseNext = true }

  UseHint -> whenIdle \{ game, input: { text, setup } } -> case Game.hint game of
    Nothing -> H.modify_ _ { message = plain text.hintNone }
    Just found -> do
      H.modify_ _
        { game = found.game
        , hint = Just found.hint
        , message = plain (foundText text setup.settings found.hint)
        }
      onView (revealCell game.state.board.size found.hint.cells)
      chime _.hint
      progress

  Pass -> whenIdle \{ match } -> when (maybe false _.versus.passing match) do
    H.modify_ letGo
    passTurn (nameIn _.passed match)

  Pause -> do
    stopPondering
    H.modify_ (letGo >>> _ { phase = Paused })
    progress

  Open output -> H.raise output

  PickCell event -> whenIdle \state -> when (Config.freeLetters state.input.setup.settings) $ withPointer event \{ point } -> do
    cell <- boardCell state point
    let chosen = cell >>= \pos -> if vacant state.game.state.board pos then Just { pos, letter: Nothing } else Nothing
    H.modify_ _ { writing = chosen }

  PickLetter letter -> whenIdle \state -> H.modify_ _ { writing = state.writing <#> _ { letter = Just letter } }
  TurnKeys index -> H.modify_ _ { keyPage = index }
  StopWriting -> H.modify_ _ { writing = Nothing }
  Confirm -> whenIdle \{ writing } -> for_ writing \{ pos, letter } -> for_ letter \chosen -> do
    H.modify_ _ { writing = Nothing, keyPage = 0 }
    play (Write chosen pos)

  Look -> do
    look
    -- 画面に入ってきた駒が、上から落ちてくるように見えないようにする
    H.modify_ \s -> if s.phase == Idle then s { settledId = s.game.state.supply.nextId } else s
  Refit -> do
    handleAction Look
    repage
  Pan x y -> do
    { panRatio, panMs } <- H.gets _.input.ui
    onView \view -> panBy panMs view (Int.toNumber x * panRatio) (Int.toNumber y * panRatio)

  Zoom larger -> do
    { ui } <- H.gets _.input
    onView \view -> zoomBy ui view (if larger then ui.zoomStep else 1.0 / ui.zoomStep)

  Press event -> do
    -- 並べた単語の上を押したときは、読むために動かせるよう広げたままにする
    onWords <- H.liftEffect (isJust <$> closest "#message.many .made" event)
    unless onWords (H.modify_ _ { unfolded = false })
    -- 盤面を動かすボタンと拡大のボタンでは、選んである駒を手放さない
    moving <- H.liftEffect (isJust <$> closest ".pan" event)
    slot <- H.liftEffect (handTileId event)
    unless (onWords || moving) (pointed event (press slot))
  ToggleWords -> H.modify_ \s -> s { unfolded = not s.unfolded }
  Move event -> pointed event drag
  Release event -> pointed event release

  Cancel -> H.modify_ \s -> s
    { gesture = Gesture.cancel s.gesture
    , held = s.held <#> _ { at = Nothing }
    , lastPoint = Nothing
    }

  Ask question -> H.modify_ _ { phase = Asking question }
  Dismiss -> do
    H.modify_ _ { phase = Idle }
    takeTurn (plain "")
  Quit -> finish ByPlayer
  Leave -> H.raise ToTitle
  Restart -> do
    { input, match, tickedAt, showings } <- H.get
    seed <- H.liftEffect (randomInt 0 top)
    -- 時計と、前の単語を消すための待ちは動き続けているので、前に進めた時刻と回数は引き継ぐ
    H.put ((initialState (input { start = New seed (_.versus <$> match) })) { tickedAt = tickedAt, showings = showings + 1 })
    onView showStart
    look
    open
  where
  -- 画面が隠れたときと、大きさが変わったときに知らせてもらう
  listen = do
    screen <- H.liftEffect window
    document <- H.liftEffect (Window.document screen)
    void $ H.subscribe $ eventListener (Web.EventType "visibilitychange") (HTMLDocument.toEventTarget document) (const (Just Hidden))
    void $ H.subscribe $ eventListener (Web.EventType "resize") (Window.toEventTarget screen) (const (Just Refit))
    fonts <- H.liftEffect letterFonts
    void $ H.subscribe $ eventListener (Web.EventType "loadingdone") fonts (const (Just Refit))

  -- 始まりを知らせ、最初の人の番にする
  open = do
    chime _.start
    progress
    takeTurn (plain "")
    void (H.fork warmUp)

  -- 選びかけの駒や文字を、すべて手放す
  letGo = _ { gesture = Gesture.idle, held = Nothing, writing = Nothing, lastPoint = Nothing }

  -- 好きな文字を置くときは、なぞる操作も手持ちも使わない
  pointed event run = whenIdle \state ->
    when (not (Config.freeLetters state.input.setup.settings) && isPrimary event) (withPointer event (run state))

-- | 作った単語のない、文だけのひとこと。
plain :: String -> Message
plain note = { made: [], note }

-- | 枠の要素があれば、それに対して行う。
onView :: forall slots m. MonadAff m => (Element -> Effect Unit) -> Run slots m Unit
onView run = H.getRef viewRef >>= traverse_ (H.liftEffect <<< run)

-- | 盤面のどこが見えているかを測る。変わっていなければ描き直さない。
look :: forall slots m. MonadAff m => Run slots m Unit
look = do
  { area, near, wide, zoom, game: { state: { board: { size } } }, input: { ui } } <- H.get
  room <- H.getRef viewRef >>= traverse \view ->
    H.liftEffect ({ arrows: _, zoom: _ } <$> arrowRoom view <*> zoomable ui view)
  measured <- for room \{ arrows, zoom: zoom' } -> rectOf viewRef \frame -> rectOf boardRef \box -> pure
    { area: visible size (toBox box) { left: frame.left, right: frame.right, top: frame.top, bottom: frame.bottom }
    -- 1px は、端数の丸めの違い。矢印のボタンがなければ収まるなら、ボタンを消す
    , wide: box.width > frame.width + 1.0 || box.height > frame.height + arrows + 1.0
    , zoom: zoom'
    }
  for_ (join (join measured)) \now' -> when (now' /= { area, wide, zoom })
    (H.modify_ _ { area = now'.area, near = drawnArea ui.spareCells size near now'.area, wide = now'.wide, zoom = now'.zoom })

-- | 単語の意味を、今の欄に収まるように分ける。
pagesOf :: forall slots m. MonadAff m => Array String -> Run slots m (Array (Array Line))
pagesOf words = do
  input@{ brief, ui } <- H.gets _.input
  let lines = meaningLines input words
  H.getRef wordRef >>= maybe (pure [ lines ]) \word -> H.liftEffect
    if brief then pack (fitsBrief ui word) lines
    else map (map \body -> { head: "", body, tail: "" }) <$> paginate (fits word) (map lineText lines)

-- | 見せている意味を分け直す。分け方が変われば、先頭から見せる。
repage :: forall slots m. MonadAff m => Run slots m Unit
repage = do
  { explained, pages } <- H.get
  pages' <- pagesOf explained
  when (pages' /= pages) (H.modify_ _ { pages = pages', page = 0 })

-- | ヒントや CPU の手が指すマスを、見えるところまで動かす。
revealCell :: Config.BoardSize -> Array Pos -> Element -> Effect Unit
revealCell size cells view = for_ (Array.head cells) \{ column, row } ->
  reveal view (centre column size.columns) (1.0 - centre row size.rows)
  where
  centre index count = (Int.toNumber index + 0.5) / Int.toNumber count

-- | 押した所にある手持ちの駒の番号。
handTileId :: Web.Event -> Effect (Maybe Int)
handTileId event = closest ".hand-tile" event >>= case _ of
  Nothing -> pure Nothing
  Just tile -> (_ >>= Int.fromString) <$> Element.getAttribute "data-id" tile

-- | 押した要素か、それを囲む要素のうち、selector に合うもの。
closest :: String -> Web.Event -> Effect (Maybe Element)
closest selector event = case Web.target event >>= Element.fromEventTarget of
  Nothing -> pure Nothing
  Just element -> Element.closest (QuerySelector selector) element

-- ------------------------------------------------------------- 指とマウスの動き

-- | 押したとき。置く操作では手持ちの駒 slot を選び、ほかの操作では選択を始める。
press :: forall slots m. MonadAff m => Maybe Int -> State -> Pointer -> Run slots m Unit
press slot state { point, button } = when (button == 0) do
  cell <- boardCell state point
  case controlOf state of
    Config.Place -> H.modify_ _
      { held = case slot of
          Just id -> Just { id, at: Nothing }
          Nothing | isJust cell -> state.held
          Nothing -> Nothing
      }
    _ -> H.modify_ _ { gesture = Gesture.press (cell >>= occupied state) state.gesture }
  H.modify_ _ { lastPoint = Just point }

-- | 押したまま動かしたとき。押していなければ何もしない。
drag :: forall slots m. MonadAff m => State -> Pointer -> Run slots m Unit
drag state { point, buttons } = for_ state.lastPoint \from ->
  -- 画面の外でボタンを離したとき
  if buttons == 0 then handleAction Cancel
  -- 指が動くたびに呼ばれるので、画面を作り直すのは1度で済ませる
  else do
    case controlOf state of
      Config.Place -> H.modify_ _ { lastPoint = Just point, held = state.held <#> _ { at = Just point } }
      Config.Trace -> do
        tiles <- passed from
        H.modify_ _ { lastPoint = Just point, gesture = foldl (flip Gesture.move) state.gesture tiles }
      Config.Swap -> do
        tiles <- passed from
        H.modify_ _ { lastPoint = Just point }
        swapWith (foldl step { gesture: state.gesture, swap: Nothing } tiles)
  where
  -- 前の位置から動く間に通った駒
  passed from = Array.mapMaybe (occupied state) <<< fromMaybe [] <$>
    onBoard point (\box -> cellsBetween state.input.ui state.game.state.board.size box from point)
  step outcome pos = if isJust outcome.swap then outcome else Gesture.swapMove pos outcome.gesture

-- | 離したとき。選び終わっていれば、1手として試す。盤面を動かした後に離したときは、何もしない。
release :: forall slots m. MonadAff m => State -> Pointer -> Run slots m Unit
release state { point } = when (isJust state.lastPoint) do
  H.modify_ _ { lastPoint = Nothing }
  case controlOf state of
    Config.Trace -> do
      let outcome = Gesture.release state.gesture
      H.modify_ _ { gesture = outcome.gesture }
      for_ outcome.submit (play <<< Trace)
    Config.Swap -> swapWith (Gesture.swapRelease state.gesture)
    Config.Place -> for_ state.held \held -> boardCell state point >>= case _ of
      Just pos -> do
        H.modify_ _ { held = Nothing }
        play (Place held.id pos)
      -- 手持ちの上で離したら選んだまま、盤面の外まで引きずったら手持ちに戻す
      Nothing -> H.modify_ _ { held = Just held { at = Nothing } }

-- | 選択を進め、入れ替える2つがそろっていれば1手として試す。
swapWith :: forall slots m. MonadAff m => Swapping -> Run slots m Unit
swapWith { gesture, swap } = do
  H.modify_ _ { gesture = gesture }
  for_ swap \(Tuple a b) -> play (Swap a b)

-- | 今の操作。始めた後は変わらない。
controlOf :: State -> Config.Control
controlOf state = state.input.setup.settings.control

-- | 駒のあるマスだけを残す。
occupied :: State -> Pos -> Maybe Pos
occupied state pos = pos <$ tileAt state.game.state.board pos

-- | 指の位置にある盤面のマス。
-- | なぞる操作では斜めに動きやすいよう角を避け、置く操作ではマス全体で受ける。
boardCell :: forall slots m. MonadAff m => State -> Point -> Run slots m (Maybe Pos)
boardCell state point = join <$> onBoard point (cellAt radius state.game.state.board.size <@> point)
  where
  radius = if controlOf state == Config.Place then wholeCell else state.input.ui.hitRadius

-- | マスの中心から角までは約0.71なので、1 ならマスのどこでも当たる。
wholeCell :: Number
wholeCell = 1.0

-- | 駒が動いている間や中断中は、何もしない。
whenIdle :: forall slots m. (State -> Run slots m Unit) -> Run slots m Unit
whenIdle run = do
  state <- H.get
  when (state.phase == Idle) (run state)

-- | 指やマウスの位置とボタン。button は押したボタン(0 が主ボタン)、
-- | buttons は今押しているボタンの組(0 なら離れている)。
type Pointer = { point :: Point, button :: Int, buttons :: Int }

-- | 出来事から指やマウスの位置を取り出して使う。それ以外の出来事なら何もしない。
withPointer
  :: forall slots m
   . Web.Event
  -> (Pointer -> Run slots m Unit)
  -> Run slots m Unit
withPointer event run = for_ (MouseEvent.fromEvent event) \mouse -> run
  { point: { x: Int.toNumber (MouseEvent.clientX mouse), y: Int.toNumber (MouseEvent.clientY mouse) }
  , button: MouseEvent.button mouse
  , buttons: MouseEvent.buttons mouse
  }

-- | 盤面の今の位置を調べて使う。大きな盤面は枠の外まで続いているので、枠の中を指しているときだけ。
onBoard :: forall a slots m. MonadAff m => Point -> (Box -> a) -> Run slots m (Maybe a)
onBoard point use = join <$> rectOf viewRef \frame ->
  if point.x < frame.left || point.x > frame.right || point.y < frame.top || point.y > frame.bottom then pure Nothing
  else rectOf boardRef (pure <<< use <<< toBox)

-- | 要素の今の位置と大きさを調べて使う。
rectOf :: forall a slots m. MonadAff m => H.RefLabel -> (DOMRect -> Run slots m a) -> Run slots m (Maybe a)
rectOf label use = H.getRef label >>= traverse \element -> H.liftEffect (getBoundingClientRect element) >>= use

-- | 要素の位置を、マスの計算に使う形に直す。
toBox :: DOMRect -> Box
toBox rect = { left: rect.left, bottom: rect.bottom, width: rect.width }

-- ------------------------------------------------------------- 1手の進行

-- | 1手を試す。受け付けられれば起きたことを見せ、受け付けられなければ、わけを伝えて元に戻す。
-- | 見せている間は phase が Idle ではないので、次の操作は受け付けない。
play :: forall slots m. MonadAff m => Move -> Run slots m Unit
play move = do
  { game } <- H.get
  case Game.play move game of
    Left rejection -> reject move rejection
    Right events -> perform events

-- | 盤面を入れ替えて描き直す。
showState :: forall slots m. S.State -> Run slots m Unit
showState state = H.modify_ \s -> s { game = s.game { state = state } }

-- | 受け付けなかった手を、わけと一緒に見せる。盤面は変わらない。
reject :: forall slots m. MonadAff m => Move -> Rejection -> Run slots m Unit
reject move rejection = do
  { game: { state }, input: { setup, text, ui } } <- H.get
  chime _.rejected
  H.modify_ _ { message = plain (rejectionText text setup rejection) }
  case move, rejection of
    Trace path, _ -> do
      H.modify_ _ { phase = Shaking path }
      wait ui.shakeMs
    -- 入れ替わったところを見せてから戻す
    Swap a b, NoWord -> do
      H.modify_ _ { phase = Moving }
      showState state { board = swapped a b state.board }
      wait ui.moveMs
      showState state
      wait ui.moveMs
    _, _ -> pure unit
  conclude

-- | 受け付けた手で起きたことを順に見せ、次の番に移るか、続ける。
perform :: forall slots m. MonadAff m => Array Event -> Run slots m Unit
perform events = do
  { game, match } <- H.get
  let
    after = Game.final events game
    turn = match <#> \one -> Match.advance { game: after, match: one }
    news = { made: Array.drop (Array.length game.state.made) after.state.made, note: "" }
  -- 動いている間に閉じられても、消した単語が残るようにする。対戦では、次の人の番から続ける
  case turn of
    Nothing -> H.raise (Progress { state: after.state, match: Nothing })
    Just (Next saved) -> H.raise (Progress { state: saved.game.state, match: Just saved.match })
    Just (Finished _ _) -> pure unit
  H.modify_ _ { hint = Nothing, settledId = game.state.supply.nextId }
  for_ (Array.mapWithIndex (\index event -> { event, made: madeIn (Array.take (index + 1) events) }) events) (showEvent words)
  case turn of
    Just outcome -> changeTurn news outcome
    Nothing -> do
      movesLeft <- H.gets (Game.movesLeft <<< _.game)
      H.modify_ _ { movesLeft = movesLeft }
      conclude
  where
  -- 続けて消えた単語も、同じ1手の分はまとめて意味を出す。消えない手では、前の意味を残す
  words = map _.word (madeIn events)
  madeIn =
    ( _ >>= case _ of
        Cleared cleared -> cleared.made
        _ -> []
    )

-- | 起きたことを1つ見せ、その動きが終わるまで待つ。words は、この1手で作るすべての単語、
-- | made は、その出来事までに作った単語。
showEvent :: forall slots m. MonadAff m => Array String -> { event :: Event, made :: Array WordMade } -> Run slots m Unit
showEvent words { event, made } = do
  { ui } <- H.gets _.input
  case event of
    Moved state -> do
      chime _.place
      H.modify_ _ { phase = Moving }
      showState state
      wait ui.moveMs
    Cleared { ids } -> do
      chime _.made
      before <- H.get
      -- 連鎖が続いても、見せる意味は1手の間変わらない。欄に収まる分け方を測るのは遅いので、1度だけにする
      pages <- if before.explained == words then pure before.pages else pagesOf words
      H.modify_ _ { phase = Vanishing ids, explained = words, pages = pages, page = 0, message = { made, note: "" }, unfolded = true }
      fadeLater
      wait ui.vanishMs
    Settled state -> do
      H.modify_ _ { phase = Moving }
      showState state
      wait ui.fallMs

-- | 今見せた単語の得点を、選んだ表示時間が過ぎたら消し、意味を1画面ずつ見せていく。
-- | 待っている間に次の単語を見せたら、何もしない。その分は、次の単語のための待ちが受け持つ。
fadeLater :: forall slots m. MonadAff m => Run slots m Unit
fadeLater = do
  { showings, input: { display } } <- H.modify \s -> s { showings = s.showings + 1, faded = { score: false, meaning: false } }
  for_ display.score.seconds \seconds -> H.fork do
    wait (inMs seconds)
    H.modify_ \s -> if s.showings == showings then s { faded = s.faded { score = true } } else s
  void (H.fork (turnPages showings))

-- | 意味を、選んだ表示時間ごとに次の画面へ切り替え、最後まで見せたら消す。
-- | 時間を選んでいなければ、turnMs ごとに切り替え、次の単語まで先頭からくり返す。
-- | 文字をつないでいる間や中断中は、意味が見えないので、時間に数えない。
turnPages :: forall slots m. MonadAff m => Int -> Run slots m Unit
turnPages showing = go 0
  where
  go shown = do
    state@{ input: { ui, display: { meaning: { seconds } } }, pages, page } <- H.get
    let left = maybe ui.turnMs inMs seconds - shown
    when (state.showings == showing) case unit of
      _ | left > 0 -> do
        began <- H.liftEffect clock
        wait (min ui.tickMs left)
        ended <- H.liftEffect clock
        go (if readable state then shown + clamp 0 ui.maxTickMs (Int.round (ended - began)) else shown)
      _ | page + 1 < Array.length pages -> do
        H.modify_ _ { page = page + 1 }
        go 0
      _ | isJust seconds -> H.modify_ \s -> s { faded = s.faded { meaning = true } }
      _ -> do
        when (page /= 0) (H.modify_ _ { page = 0 })
        go 0

  readable state = Array.null (selected state) && case state.phase of
    Paused -> false
    Asking _ -> false
    Over _ -> false
    _ -> true

-- | 1手が済んだ後、続けるか、終わるか、中断するかを決める。
conclude :: forall slots m. MonadAff m => Run slots m Unit
conclude = do
  state@{ game, movesLeft, match, pauseNext } <- H.get
  H.modify_ _ { pauseNext = false }
  -- 対戦では、時間が切れても全体は終わらず、次の人に回る
  if isJust match && outOfTime state then passTurn (nameIn _.turnTimeUp match)
  else case next game movesLeft of
    Over end -> finish end
    _ | pauseNext -> handleAction Pause
    phase -> H.modify_ _ { phase = phase }

-- ------------------------------------------------------------------- 対戦

-- | 時計を進める要があるか。
isTimed :: State -> Boolean
isTimed state = isJust state.input.setup.settings.timeLimitSeconds || isJust (state.match >>= _.versus.turnSeconds)

-- | 持ち時間か、この1手の時間を使い切ったか。
outOfTime :: State -> Boolean
outOfTime state = Game.timeUp state.game || maybe false Match.turnOver state.match

-- | 番の人の名前を入れた文。
nameIn :: (Config.Text -> String) -> Maybe Match -> Config.Text -> String
nameIn choose match text = nameText (choose text) (maybe "" _.name (match >>= Match.current))

-- | 手を打たずに次の人に回す。words は、そのわけを伝える文。
passTurn :: forall slots m. MonadAff m => (Config.Text -> String) -> Run slots m Unit
passTurn words = do
  { game, match, input: { text } } <- H.get
  for_ match \one -> do
    H.modify_ _ { hint = Nothing }
    changeTurn (plain (words text)) (Match.pass { game, match: one })
    { phase } <- H.get
    case phase of
      Over _ -> pure unit
      _ -> progress

-- | 次の人の番にするか、対戦を終える。news は、終わった番に起きたこと。
changeTurn :: forall slots m. MonadAff m => Message -> Turn -> Run slots m Unit
changeTurn news = case _ of
  Finished end { game, match } -> do
    H.modify_ _ { game = game, match = Just match, message = news, unfolded = true }
    finish (Matched end)
  Next { game, match } -> do
    H.modify_ _ { game = game, match = Just match, movesLeft = Game.movesLeft game, phase = Idle }
    takeTurn news

-- | 番の人を知らせ、CPU なら考え始める。1人のプレイでは何もしない。
takeTurn :: forall slots m. MonadAff m => Message -> Run slots m Unit
takeTurn news = do
  { game, match, phase, pauseNext, input: { text } } <- H.get
  when (phase == Idle) $ for_ match \one -> for_ (Match.current one) \player -> do
    let
      say words = H.modify_ _ { message = news { note = joinWith "\n" (Array.filter (_ /= "") [ news.note, nameIn words match text ]) }, unfolded = true, pauseNext = false }
    case player.cpu of
      Nothing -> say _.turnOf
      Just _ -> do
        say _.thinking
        H.modify_ _ { phase = Thinking }
        unless pauseNext do
          fork <- H.fork (ponder game one player)
          H.modify_ _ { pondering = Just fork }
    when pauseNext (handleAction Pause)

-- | CPU の番。考え、選んだ手を見せてから打つ。
ponder :: forall slots m. MonadAff m => Game -> Match -> Player -> Run slots m Unit
ponder game match player = for_ player.cpu \thought -> do
  { input: { versus: { limits } } } <- H.get
  -- 番が変わったことを先に見せる
  wait limits.sliceMs
  mind <- recall player.seed thought
  began <- H.liftEffect clock
  let
    Tuple pause gen = pauseMs limits mind game match match.gen
    budget = maybe limits.budgetMs (\ms -> min limits.budgetMs (ms / limits.budgetShare)) (Match.left game match)
    thinking = begin limits mind game.state match { gen = gen }
  Tuple move after <- H.liftAff (reason limits.sliceMs (began + Int.toNumber budget) thinking)
  ended <- H.liftEffect clock
  wait (max 0 (pause - Int.round (ended - began)))
  -- ここからは中断できない
  H.modify_ \s -> s { phase = Moving, pondering = Nothing, match = s.match <#> _ { gen = after } }
  case move of
    Nothing -> passTurn (nameIn _.passed (Just match))
    Just chosen -> do
      demonstrate chosen
      H.modify_ _ { gesture = Gesture.idle, held = Nothing, writing = Nothing }
      play chosen

-- | CPU の頭の中。作るのに時間がかかるので、1度作ったら覚えておく。
recall :: forall slots m. MonadAff m => Int -> Thought -> Run slots m Mind
recall seed thought = do
  { input: { setup }, minds } <- H.get
  case Array.find (\one -> one.seed == seed) minds of
    Just { mind } -> pure mind
    Nothing -> do
      let mind = mindOf setup seed thought
      H.liftEffect (prime mind.setup.dictionary)
      H.modify_ \s -> s { minds = Array.snoc s.minds { seed, mind } }
      pure mind

-- | 対戦が始まったら、CPU の頭の中を先に作っておく。人が1手目を考えている間に済むので、CPU の最初の番が早くなる。
-- | 画面が止まらないよう、始めの動きが終わるのを待ち、1人ずつ間を空けて作る。
warmUp :: forall slots m. MonadAff m => Run slots m Unit
warmUp = do
  { match, input: { ui } } <- H.get
  for_ (maybe [] _.players match) \player -> for_ player.cpu \thought -> do
    wait ui.fallMs
    recall player.seed thought

-- | CPU がこれから打つ手を、人が選ぶときと同じ見た目で示す。
-- | 大きな盤面では、選んだマスを見えるところまで動かす。
demonstrate :: forall slots m. MonadAff m => Move -> Run slots m Unit
demonstrate move = do
  { game: { state: { board: { size } } }, input: { versus: { showMs } } } <- H.get
  let
    look' = onView <<< revealCell size
    choosing path = H.modify_ \s -> s { gesture = s.gesture { selection = path } }
  case move of
    -- 1文字ずつ、つなぐ順に見せる
    Trace path -> for_ (Array.range 1 (Array.length path)) \count -> do
      choosing (Array.take count path)
      look' (Array.drop (count - 1) path)
      wait showMs.letter
    Swap a b -> do
      choosing [ a, b ]
      look' [ a ]
      wait showMs.choice
    Place id pos -> do
      H.modify_ _ { held = Just { id, at: Nothing }, hint = Just { cells: [ pos ], tile: Just id, letter: Nothing } }
      look' [ pos ]
      wait showMs.choice
    Write letter pos -> do
      H.modify_ _ { writing = Just { pos, letter: Just letter } }
      look' [ pos ]
      wait showMs.choice

-- | 画面が止まらないよう、少し考えるごとに手を休める。期限が来たら、そこまでで決める。
reason :: Int -> Number -> Thinking -> Aff (Tuple (Maybe Move) Gen)
reason sliceMs deadline = rest
  where
  rest thinking = do
    breathe
    began <- liftEffect clock
    if began >= deadline then pure (hasten thinking) else go (began + Int.toNumber sliceMs) thinking
  go until thinking = case step thinking of
    Right decided -> pure decided
    Left further -> do
      at <- liftEffect clock
      if at >= until then rest further else go until further

-- | 今の時刻(ミリ秒)。
clock :: Effect Number
clock = now <#> \at -> let Milliseconds ms = unInstant at in ms

-- | 考えるのをやめさせる。
stopPondering :: forall slots m. Run slots m Unit
stopPondering = do
  pondering <- H.gets _.pondering
  for_ pondering H.kill
  H.modify_ _ { pondering = Nothing }

-- | 結果を出し、記録を残すよう親に伝える。
finish :: forall slots m. MonadAff m => End -> Run slots m Unit
finish end = do
  { game: { state }, match, input: { best } } <- H.get
  H.modify_ _ { phase = Over end, newBest = state.score > fromMaybe 0 best }
  chime _.over
  H.raise (Ended { state, match })

-- | 途中の状態を保存するよう親に伝える。
progress :: forall slots m. Run slots m Unit
progress = do
  { game: { state }, match } <- H.get
  H.raise (Progress { state, match })

-- | 効果音を鳴らす。
chime :: forall slots m. MonadAff m => (Effects -> Score) -> Run slots m Unit
chime choose = do
  { sound: { playback, effects }, volume } <- H.gets _.input
  H.liftEffect (playEffect playback volume (choose effects))

-- | 動きを見せるために待つ。
wait :: forall slots m. MonadAff m => Int -> Run slots m Unit
wait ms = H.liftAff (delay (Milliseconds (Int.toNumber ms)))
