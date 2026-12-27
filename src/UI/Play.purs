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

import Core.Board (tileAt, vacant)
import Core.Config as Config
import Core.Game (Game, Move(..))
import Core.Game as Game
import Core.Mode.Swap (swapped)
import Core.Sound (Effects, Score)
import Core.State (Event(..), Rejection(..))
import Control.Monad.Rec.Class (forever)
import Data.Array ((!!))
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl, for_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.String (joinWith)
import Data.DateTime.Instant (unInstant)
import Data.Time.Duration (Milliseconds(..))
import Data.Tuple (Tuple(..))
import Effect.Aff (delay)
import Effect.Aff.Class (class MonadAff)
import Effect.Now (now)
import Effect.Random (randomInt)
import Halogen as H
import Halogen.Query.Event (eventListener)
import UI.Browser (isHidden, playEffect)
import UI.Gesture (Box, Point, cellAt, cellsBetween)
import UI.Gesture as Gesture
import UI.Play.View (Action(..), End(..), Input, Output(..), Phase(..), Start(..), State, boardRef, handRef, handSize, render)
import UI.Play.View (Input, Output(..), Start(..)) as View
import UI.Text (fill, rejectionText)
import Web.DOM.Element (getBoundingClientRect)
import Web.Event.Event (Event, EventType(..)) as Web
import Web.HTML (window)
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.Window as Window
import Web.HTML.HTMLElement as HTMLElement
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
  game = case input.start of
    New seed -> Game.start setup seed
    Resume state -> { setup, state }
  movesLeft = Game.movesLeft game

-- | 1手が済んだときに、続けられるか、終わりか。
next :: Game -> Int -> Phase
next game movesLeft
  | Game.timeUp game = Over TimeUp
  | movesLeft == 0 = Over NoMoves
  | otherwise = Idle

-- ------------------------------------------------------------- 操作への応答

handleAction :: forall slots m. MonadAff m => Action -> H.HalogenM State Action slots Output m Unit
handleAction = case _ of
  Initialize -> do
    { phase, input: { setup, ui } } <- H.get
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
        if state.input.setup.settings.control == Config.Trace && Array.length selection > 1 then play (Trace selection)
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

  Press event -> whenHolding \state -> withPointer event \pointer -> when (pointer.button == 0) do
    cell <- boardCell state pointer.point
    case state.input.setup.settings.control of
      Config.Place -> do
        let hand = handSize state.input.setup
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
          case state.input.setup.settings.control of
            Config.Place -> H.modify_ _ { held = state.held <#> _ { at = Just pointer.point } }
            control -> do
              box <- locate boardRef Just
              let
                size = state.game.state.board.size
                passed = fromMaybe [] (box <#> \b -> cellsBetween state.input.ui size b from pointer.point)
                tiles = Array.mapMaybe (occupied state) passed
              if control == Config.Trace then
                H.modify_ _ { gesture = foldl (flip Gesture.move) state.gesture tiles }
              else do
                let
                  step outcome pos = if isJust outcome.swap then outcome else Gesture.swapMove pos outcome.gesture
                swapWith (foldl step { gesture: state.gesture, swap: Nothing } tiles)

  Release event -> whenHolding \state -> do
    H.modify_ _ { lastPoint = Nothing }
    case state.input.setup.settings.control of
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
    { input, tickedAt } <- H.get
    seed <- H.liftEffect (randomInt 0 top)
    -- 時計は動き続けているので、前に進めた時刻は引き継ぐ
    H.put ((initialState (input { start = New seed })) { tickedAt = tickedAt })
    chime _.start
    progress
  where
  -- 選びかけの駒や文字を、すべて手放す
  letGo = _ { gesture = Gesture.idle, held = Nothing, writing = Nothing, lastPoint = Nothing }

  -- 好きな文字を置くときは、なぞる操作も手持ちも使わない
  whenHolding run = whenIdle \state -> when (not (Config.freeLetters state.input.setup.settings)) (run state)

  occupied state pos = pos <$ tileAt state.game.state.board pos

  -- なぞる操作では斜めに動きやすいよう角を避け、置く操作ではマス全体で受ける
  boardCell state point = locate boardRef (cellAt radius state.game.state.board.size <@> point)
    where
    radius = if state.input.setup.settings.control == Config.Place then wholeCell else state.input.ui.hitRadius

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
  { game: { state }, input: { best } } <- H.get
  H.modify_ _ { phase = Over end, newBest = state.score > fromMaybe 0 best }
  chime _.over
  H.raise (Ended state)

-- | 途中の状態を保存するよう親に伝える。
progress :: forall slots m. H.HalogenM State Action slots Output m Unit
progress = H.gets _.game.state >>= H.raise <<< Progress

-- | 効果音を鳴らす。
chime :: forall slots m. MonadAff m => (Effects -> Score) -> H.HalogenM State Action slots Output m Unit
chime choose = do
  { effects, volume } <- H.gets _.input
  when (volume > 0.0) (H.liftEffect (playEffect volume (choose effects)))

-- | 動きを見せるために待つ。
wait :: forall slots m. MonadAff m => Int -> H.HalogenM State Action slots Output m Unit
wait ms = H.liftAff (delay (Milliseconds (Int.toNumber ms)))
