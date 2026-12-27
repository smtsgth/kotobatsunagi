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
import Core.Bundled (fill)
import Core.Config as Config
import Core.Game (Game, Move(..))
import Core.Game as Game
import Core.Mode.Swap (swapped)
import Core.Sound (Effects, Score)
import Core.State (Event(..), Hint, Rejection(..))
import Data.Array as Array
import Data.DateTime.Instant (unInstant)
import Data.Either (Either(..))
import Data.Foldable (foldl, for_, traverse_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.String (joinWith)
import Data.Time.Duration (Milliseconds(..))
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (delay)
import Effect.Aff.Class (class MonadAff)
import Effect.Now (now)
import Effect.Random (randomInt)
import Halogen as H
import Halogen.Query.Event (eventListener)
import UI.Browser (isHidden, isPrimary, panBy, panWithTwoFingers, playEffect, reveal, showMiddle)
import UI.Gesture (Box, Point, Swapping, cellAt, cellsBetween, visible)
import UI.Gesture as Gesture
import UI.Play.View (Action(..), End(..), Input, Output(..), Phase(..), Start(..), State, boardRef, render, viewRef)
import UI.Play.View (Input, Output(..), Start(..)) as View
import UI.Text (foundText, openingText, rejectionText)
import Web.DOM.Element (DOMRect, Element, getBoundingClientRect)
import Web.DOM.Element as Element
import Web.DOM.ParentNode (QuerySelector(..))
import Web.Event.Event (Event, EventType(..), target) as Web
import Web.HTML (window)
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.Window as Window
import Web.UIEvent.MouseEvent as MouseEvent

component :: forall query m. MonadAff m => H.Component query Input Output m
component = H.mkComponent
  { initialState
  , render
  , eval: H.mkEval H.defaultEval { handleAction = handleAction, initialize = Just Initialize, receive = Just <<< Receive }
  }

initialState :: Input -> State
initialState input@{ setup, text } =
  { input
  , newBest: false
  , game
  , movesLeft
  , gesture: Gesture.idle
  , held: Nothing
  , writing: Nothing
  , keyPage: 0
  , lastPoint: Nothing
  , phase: next game movesLeft
  , message: openingText text setup.settings
  , explained: []
  , hint: Nothing
  , tickedAt: Nothing
  , pauseNext: false
  -- 描いた後で測るまでの、仮の範囲
  , area: { left: 0, right: min 20 size.columns - 1, bottom: 0, top: min 20 size.rows - 1 }
  , wide: false
  , settledId: 0
  }
  where
  game = case input.start of
    New seed -> Game.start setup seed
    Resume state -> { setup, state }
  movesLeft = Game.movesLeft game
  { size } = game.state.board

-- | 1手が済んだときに、続けられるか、終わりか。
next :: Game -> Int -> Phase
next game movesLeft
  | Game.timeUp game = Over TimeUp
  | movesLeft == 0 = Over NoMoves
  | otherwise = Idle

-- ------------------------------------------------------------- 操作への応答

-- | 画面の状態を変え、親に知らせ、待ったり音を鳴らしたりできる処理。
type Run slots m = H.HalogenM State Action slots Output m

handleAction :: forall slots m. MonadAff m => Action -> Run slots m Unit
handleAction = case _ of
  Initialize -> do
    { phase, input: { setup, ui } } <- H.get
    document <- H.liftEffect (Window.document =<< window)
    void $ H.subscribe $ eventListener (Web.EventType "visibilitychange") (HTMLDocument.toEventTarget document) (const (Just Hidden))
    screen <- H.liftEffect window
    void $ H.subscribe $ eventListener (Web.EventType "resize") (Window.toEventTarget screen) (const (Just Look))
    onView panWithTwoFingers
    onView showMiddle
    look
    when (isJust setup.settings.timeLimitSeconds) $ void $ H.fork $ forever do
      wait ui.tickMs
      handleAction Tick
    case phase of
      Over end -> finish end
      _ -> do
        chime _.start
        progress

  -- プレイの間に変わるのは、音量と最高点だけ
  Receive input -> H.modify_ _ { input = input }

  Tick -> do
    Milliseconds at <- H.liftEffect (unInstant <$> now)
    state <- H.get
    H.modify_ _ { tickedAt = Just at }
    when (state.phase == Idle) $ for_ state.tickedAt \before -> do
      -- 端末の時計が変わっても、大きく進めたり戻したりしない
      let elapsed = clamp 0 state.input.ui.maxTickMs (Int.round (at - before))
      H.modify_ _ { game = Game.tick elapsed state.game }
      over <- H.gets (Game.timeUp <<< _.game)
      -- 時間が切れたとき、なぞっている途中の単語があれば、それまでを判定する
      when over do
        H.modify_ letGo
        let selection = state.gesture.selection
        if controlOf state == Config.Trace && Array.length selection > 1 then play (Trace selection)
        else conclude

  -- 時間のあるプレイだけ、画面を離れたら中断する
  Hidden -> do
    hidden <- H.liftEffect isHidden
    { phase, input: { setup } } <- H.get
    when (hidden && isJust setup.settings.timeLimitSeconds) $
      if phase == Idle then handleAction Pause
      else H.modify_ _ { pauseNext = true }

  UseHint -> whenIdle \{ game, input: { text, setup } } -> case Game.hint game of
    Nothing -> H.modify_ _ { message = text.hintNone }
    Just found -> do
      H.modify_ _
        { game = found.game
        , hint = Just found.hint
        , message = foundText text setup.settings found.hint
        }
      onView (revealCell game.state.board.size found.hint)
      chime _.hint
      progress

  Pause -> do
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
  Pan x y -> do
    ratio <- H.gets _.input.ui.panRatio
    onView \view -> panBy view (Int.toNumber x * ratio) (Int.toNumber y * ratio)

  Press event -> do
    slot <- H.liftEffect (handTileId event)
    pointed event (press slot)
  Move event -> pointed event drag
  Release event -> pointed event release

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
    { input, tickedAt } <- H.get
    seed <- H.liftEffect (randomInt 0 top)
    -- 時計は動き続けているので、前に進めた時刻は引き継ぐ
    H.put ((initialState (input { start = New seed })) { tickedAt = tickedAt })
    onView showMiddle
    look
    chime _.start
    progress
  where
  -- 選びかけの駒や文字を、すべて手放す
  letGo = _ { gesture = Gesture.idle, held = Nothing, writing = Nothing, lastPoint = Nothing }

  -- 好きな文字を置くときは、なぞる操作も手持ちも使わない
  pointed event run = whenIdle \state ->
    when (not (Config.freeLetters state.input.setup.settings) && isPrimary event) (withPointer event (run state))

-- | 枠の要素があれば、それに対して行う。
onView :: forall slots m. MonadAff m => (Element -> Effect Unit) -> Run slots m Unit
onView run = H.getRef viewRef >>= traverse_ (H.liftEffect <<< run)

-- | 盤面のどこが見えているかを測る。変わっていなければ描き直さない。
look :: forall slots m. MonadAff m => Run slots m Unit
look = do
  { area, wide, game: { state: { board: { size } } } } <- H.get
  measured <- rectOf viewRef \frame -> rectOf boardRef \box -> pure
    { area: visible size (toBox box) { left: frame.left, right: frame.right, top: frame.top, bottom: frame.bottom }
    -- 1px は、端数の丸めの違い
    , wide: box.width > frame.width + 1.0 || box.height > frame.height + 1.0
    }
  for_ (join measured) \now' -> when (now' /= { area, wide }) (H.modify_ _ { area = now'.area, wide = now'.wide })

-- | ヒントが指すマスを、見えるところまで動かす。
revealCell :: Config.BoardSize -> Hint -> Element -> Effect Unit
revealCell size hint view = for_ (Array.head hint.cells) \{ column, row } ->
  reveal view (centre column size.columns) (1.0 - centre row size.rows)
  where
  centre index count = (Int.toNumber index + 0.5) / Int.toNumber count

-- | 押した所にある手持ちの駒の番号。
handTileId :: Web.Event -> Effect (Maybe Int)
handTileId event = case Web.target event >>= Element.fromEventTarget of
  Nothing -> pure Nothing
  Just element -> Element.closest (QuerySelector ".hand-tile") element >>= case _ of
    Nothing -> pure Nothing
    Just tile -> (_ >>= Int.fromString) <$> Element.getAttribute "data-id" tile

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
  else do
    H.modify_ _ { lastPoint = Just point }
    case controlOf state of
      Config.Place -> H.modify_ _ { held = state.held <#> _ { at = Just point } }
      Config.Trace -> do
        tiles <- passed from
        H.modify_ _ { gesture = foldl (flip Gesture.move) state.gesture tiles }
      Config.Swap -> do
        tiles <- passed from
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

toBox :: DOMRect -> Box
toBox rect = { left: rect.left, bottom: rect.bottom, width: rect.width }

-- ------------------------------------------------------------- 1手の進行

-- | 1手を試し、起きたことを順に見せる。
-- | 見せている間は phase が Idle ではないので、次の操作は受け付けない。
play :: forall slots m. MonadAff m => Move -> Run slots m Unit
play move = do
  { game, input: { setup, text, ui } } <- H.get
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
      H.modify_ _ { hint = Nothing, settledId = game.state.supply.nextId }
      -- 続けて消えた単語も、同じ1手の分はまとめて意味を出す。消えない手では、前の意味を残す
      let
        words = events >>= case _ of
          Cleared cleared -> map _.word cleared.made
          _ -> []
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
            , explained = words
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
conclude :: forall slots m. MonadAff m => Run slots m Unit
conclude = do
  { game, movesLeft, pauseNext } <- H.get
  H.modify_ _ { pauseNext = false }
  case next game movesLeft of
    Over end -> finish end
    _ | pauseNext -> handleAction Pause
    phase -> H.modify_ _ { phase = phase }

-- | 結果を出し、記録を残すよう親に伝える。
finish :: forall slots m. MonadAff m => End -> Run slots m Unit
finish end = do
  { game: { state }, input: { best } } <- H.get
  H.modify_ _ { phase = Over end, newBest = state.score > fromMaybe 0 best }
  chime _.over
  H.raise (Ended state)

-- | 途中の状態を保存するよう親に伝える。
progress :: forall slots m. Run slots m Unit
progress = H.gets _.game.state >>= H.raise <<< Progress

-- | 効果音を鳴らす。
chime :: forall slots m. MonadAff m => (Effects -> Score) -> Run slots m Unit
chime choose = do
  { effects, volume } <- H.gets _.input
  H.liftEffect (playEffect volume (choose effects))

-- | 動きを見せるために待つ。
wait :: forall slots m. MonadAff m => Int -> Run slots m Unit
wait ms = H.liftAff (delay (Milliseconds (Int.toNumber ms)))
