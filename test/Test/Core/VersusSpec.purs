module Test.Core.VersusSpec (spec) where

import Prelude

import Core.Config (Amount(..), Control, Hand(..))
import Core.Config as Config
import Core.Cpu (Mind, begin, hasten, mindOf, think)
import Core.Dictionary (words)
import Core.Game (Move(..))
import Core.Game as Game
import Core.Match (Finish(..), Match, Turn(..), advance, pass, rank, start, tick, turnOver, winners)
import Core.State (Setup)
import Core.Versus (Kind(..), Limits, Seat, Thought, Versus, VersusInfo, adjust, enough, parseVersus, presetOf, thoughtOf, valuesOf)
import Data.Argonaut.Core (stringify)
import Data.Argonaut.Decode (decodeJson, printJsonDecodeError)
import Data.Argonaut.Encode (encodeJson)
import Data.Array ((!!))
import Data.Array as Array
import Data.Bifunctor (lmap)
import Data.Either (Either(..), isLeft)
import Data.Foldable (for_, sum)
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Set as Set
import Data.String (Pattern(..), Replacement(..), replace)
import Data.String.CodePoints as String
import Data.Tuple (Tuple(..), fst)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Effect.Exception (throw)
import Foreign.Object as Object
import Test.Fixture (at, boardOf, failLeft, setupWith, shipped, sources)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual, shouldSatisfy)
import Tools.Files (readDictionary, readEasy)

-- | 対戦の1つの場面。
type Board = { game :: Game.Game, match :: Match }

spec :: Spec Unit
spec = do
  describe "Core.Versus" do
    it "同梱の性格の値は、つまみで選べる値だけ" do
      { versus } <- shipped
      for_ versus.presets \preset -> for_ (versus.groups >>= _.params) \param ->
        ((_ `mod` param.step) <<< (_ - param.min) <$> Object.lookup param.id preset.values) `shouldEqual` Just 0

    it "足りない項目、知らない項目、範囲の外の値を拒む" do
      { versus } <- sources
      let broken from to = isLeft (parseVersus "versus.json" (replace (Pattern from) (Replacement to) versus))
      broken "" "" `shouldEqual` false
      broken "\"slip\": 5" "\"slip\": 101" `shouldEqual` true
      broken "\"slip\": 5" "\"slap\": 5" `shouldEqual` true
      broken "\"id\": \"slip\"" "\"id\": \"slap\"" `shouldEqual` true
      broken "\"preset\": \"calm\"" "\"preset\": \"nobody\"" `shouldEqual` true

    it "変えた項目だけを性格に重ね、同じ値に戻せば変えていないことになる" do
      { versus: info } <- shipped
      let
        seat = cpu "strong"
        changed = adjust info "depth" 4 seat
        original = presetOf info seat >>= _.values >>> Object.lookup "depth"
      map _.depth (thoughtOf info changed) `shouldEqual` Just 4
      map _.sight (thoughtOf info changed) `shouldEqual` map _.sight (thoughtOf info seat)
      Object.size (adjust info "depth" (fromMaybe 0 original) changed).changed `shouldEqual` 0
      -- 範囲の外や、なくなった項目は使わない
      valuesOf info seat { changed = Object.fromFoldable [ Tuple "depth" 99, Tuple "gone" 1 ] } `shouldEqual` valuesOf info seat

    it "2人以上で始められる" do
      { versus: { defaults } } <- shipped
      enough defaults `shouldEqual` true
      enough (defaults { seats = [ human "あ", (human "い") { kind = Vacant } ] }) `shouldEqual` false
      Array.length defaults.seats `shouldEqual` 4

  describe "Core.Match" do
    it "交代しながら得点を付け、使った単語は全員で共有する" do
      begun <- cats [ human "あ", human "い" ]
      next <- played (Trace [ at 0 1, at 1 1 ]) begun
      next.match.turn `shouldEqual` 1
      scores next `shouldEqual` [ 40, 0 ]
      map _.word next.game.state.made `shouldEqual` [ "ねこ" ]
      isLeft (Game.play (Trace [ at 0 0, at 1 0 ]) next.game) `shouldEqual` true
      again <- played (Trace [ at 2 1, at 2 0 ]) next
      again.match.turn `shouldEqual` 0
      scores again `shouldEqual` [ 40, 40 ]
      map (_.made >>> map _.word) again.match.players `shouldEqual` [ [ "ねこ" ], [ "いぬ" ] ]

    it "全員が続けてパスすると終わる。1人が手を打てば数え直す" do
      begun <- cats [ human "あ", human "い" ]
      one <- going (pass begun)
      two <- played (Trace [ at 0 1, at 1 1 ]) one
      two.match.passes `shouldEqual` 0
      three <- going (pass two)
      finishOf (pass three) `shouldEqual` Just AllPassed

    it "パスなしでは、全員が続けて時間切れになると終わる" do
      begun <- withoutPassing <$> cats [ human "あ", human "い" ]
      one <- going (pass begun)
      finishOf (pass one) `shouldEqual` Just AllLate

    it "打てる手がない人は、パスの有無にかかわらず飛ばす" do
      { versus: info } <- shipped
      setup <- real Config.Place
      let
        begun = start info (table info [ human "あ", human "い", human "う" ]) setup 3
        -- 2人目の手持ちだけを空にする
        emptied = begun { match { players = Array.mapWithIndex (\index player -> if index == 1 then player { hand = [] } else player) begun.match.players } }
      for_ [ emptied, withoutPassing emptied ] \board -> do
        next <- going (advance board)
        next.match.turn `shouldEqual` 2

    it "作れる単語がなくなるか、目標の点に届くと終わる" do
      begun <- cats [ human "あ", human "い" ]
      one <- played (Trace [ at 0 1, at 1 1 ]) begun
      two <- played (Trace [ at 2 1, at 2 0 ]) one
      last <- tried (Trace [ at 3 1, at 3 0 ]) two
      finishOf last `shouldEqual` Just Stuck
      goal <- tried (Trace [ at 0 1, at 1 1 ]) begun { match { versus { goal = Just 40 } } }
      finishOf goal `shouldEqual` Just GoalReached

    it "持ち時間、手持ち、ヒントは1人ずつ" do
      { versus: info } <- shipped
      setup <- timed <$> real Config.Place
      let begun = start info (table info [ human "あ", human "い" ]) setup 3
      Array.nub (map (_.hand >>> Array.length) begun.match.players) `shouldEqual` [ 5 ]
      begun.game.state.supply.remaining `shouldEqual` Limited 30
      next <- going (pass begun { game = Game.tick 5000 begun.game })
      next.game.state.timeLeftMs `shouldEqual` Just 60000
      next.game.state.hand `shouldEqual` fromMaybe [] (_.hand <$> begun.match.players !! 1)
      back <- going (pass (next { match { passes = 0 } }))
      back.game.state.timeLeftMs `shouldEqual` Just 55000
      back.game.state.hand `shouldEqual` begun.game.state.hand
      -- 時間を使い切った人は飛ばす
      out <- going (pass back { game = Game.tick 60000 back.game })
      out.match.turn `shouldEqual` 1
      alone <- going (advance out)
      alone.match.turn `shouldEqual` 1
      finishOf (pass alone { game = Game.tick 60000 alone.game }) `shouldEqual` Just OutOfTime

    it "全文字を1個ずつ持つ設定では、全員が全文字を持つ" do
      { versus: info } <- shipped
      setup <- real Config.Place
      let
        begun = start info (table info [ human "あ", human "い" ]) (setup { settings { place { hand = OneEach } } }) 3
        hands = map _.hand begun.match.players
      map (map _.letter) hands `shouldEqual` Array.replicate 2 (map _.letter setup.tiles.tiles)
      Array.length (Array.nub (map _.id (Array.concat hands))) `shouldEqual` (2 * Array.length setup.tiles.tiles)

    it "1手の時間は、番が変わると戻る" do
      { versus: info } <- shipped
      setup <- real Config.Trace
      let begun = start info ((table info [ human "あ", human "い" ]) { turnSeconds = Just 15 }) setup 1
      turnOver (tick 15000 begun.match) `shouldEqual` true
      next <- going (pass begun { match = tick 15000 begun.match })
      next.match.turnLeftMs `shouldEqual` Just 15000

    it "JSON にして読み戻すと、同じ続きになる" do
      begun <- cats [ human "あ", cpu "strong" ]
      match <- failLeft (lmap printJsonDecodeError (decodeJson (encodeJson begun.match)))
      stringify (encodeJson (match :: Match)) `shouldEqual` stringify (encodeJson begun.match)

    it "同じ得点は同じ順位" do
      begun <- cats [ human "あ", human "い", human "う" ]
      let match = begun.match { players = Array.zipWith (\player score -> player { score = score }) begun.match.players [ 40, 90, 90 ] }
      map (\{ place, player } -> Tuple place player.name) (rank match) `shouldEqual` [ Tuple 1 "い", Tuple 1 "う", Tuple 3 "あ" ]
      map _.name (winners match) `shouldEqual` [ "い", "う" ]

    it "くじでも、全員が1度ずつ席に着く" do
      { versus: info } <- shipped
      setup <- real Config.Trace
      let names seed = map _.name (start info ((table info (map human [ "あ", "い", "う", "え" ])) { shuffled = true }) setup seed).match.players
      Array.sort (names 1) `shouldEqual` [ "あ", "い", "う", "え" ]
      (Array.length (Array.nub (map names (Array.range 1 8))) > 1) `shouldEqual` true

  describe "Core.Cpu" do
    it "語彙の割合と長さの範囲だけの単語を知っている" do
      setup <- real Config.Trace
      thought <- perfect
      let
        known = words (mindOf setup 1 thought { vocabulary = 30, easyWords = 100, shortest = 3, longest = 5 }).setup.dictionary
        within = Array.filter (\word -> between 3 5 (String.length word)) (words setup.dictionary)
        share = Array.length known * 100 / Array.length within
      share `shouldSatisfy` between 27 34
      Array.all (between 3 5 <<< String.length) known `shouldEqual` true
      Array.all (Set.member <@> Set.fromFoldable known) (Array.filter (Set.member <@> setup.easy) within) `shouldEqual` true

    it "何も知らなければパスする" do
      thought <- perfect
      begun <- cats [ human "あ", human "い" ]
      choice thought { vocabulary = 0, easyWords = 0 } begun `shouldSatisfy` isNothing

    it "パスなしでは、何も知らなくても、時間が尽きても、打てる手を選ぶ" do
      thought <- perfect
      { versus: info } <- shipped
      for_ [ Config.Trace, Config.Swap, Config.Place ] \control -> do
        setup <- real control
        let
          { game, match } = withoutPassing (start info (table info [ human "あ", human "い" ]) setup 5)
          mind = mindOf setup 1 thought { vocabulary = 0, easyWords = 0 }
        for_ [ think, hasten ] \decide ->
          (fst (decide (begin limits mind game.state match)) <#> \move -> isLeft (Game.play move game)) `shouldEqual` Just false

    it "パスなしでも、知っている単語があれば、その中から選ぶ" do
      thought <- perfect
      begun <- withoutPassing <$> cats [ human "あ", human "い" ]
      choice thought begun `shouldEqual` choice thought begun { match { versus { passing = true } } }

    it "見落としても、うっかりしても、打てる手を選ぶ" do
      thought <- perfect
      for_ [ Config.Trace, Config.Swap, Config.Place ] \control -> do
        { versus: info } <- shipped
        setup <- real control
        for_ [ thought { miss = 100, sight = 1 }, thought { slip = 100 }, thought { whim = 200, mercy = 10 } ] \careless -> do
          let begun = start info (table info [ human "あ", human "い" ]) setup 5
          (choice careless begun <#> \move -> isLeft (Game.play move begun.game)) `shouldEqual` Just false

    it "得点を重んじれば長い単語を、短いものを好めば短い単語を選ぶ" do
      thought <- perfect
      begun <- sample [ "さくら", "ぬやま" ] [ "さく", "さくら" ]
      choice thought begun `shouldEqual` Just (Trace [ at 0 1, at 1 1, at 2 1 ])
      choice thought { points = 0, length = -10 } begun `shouldEqual` Just (Trace [ at 0 1, at 1 1 ])

    it "先を読んで、相手に高い点を渡す手を避ける" do
      thought <- perfect
      -- 「ぬま」を消すと「さくら」が一直線に落ちてきて、相手が作れる。「いぬ」なら作れない
      begun <- sample [ "さ...", "ぬ..い", "まくらろ" ] [ "いろ", "さくら", "ぬま" ]
      let sly = thought { depth = 1, guard = 100, low = 0 }
      choice sly begun `shouldEqual` Just (Trace [ at 3 1, at 3 0 ])

    it "これから入る駒を知らずに選ぶ" do
      thought <- perfect
      { versus: info } <- shipped
      setup <- real Config.Trace
      let
        begun = start info (table info [ human "あ", human "い" ]) setup 7
        other = start info (table info [ human "あ", human "い" ]) setup 8
        swapped = begun { game { state { supply { gen = other.game.state.supply.gen } } } }
        deep = thought { depth = 2, guard = 100, plan = 100 }
      choice deep swapped `shouldEqual` choice deep begun

    it "どの操作でも、性格どうしの対戦は必ず終わり、得点の合計が合う" do
      { versus: info } <- shipped
      for_ [ Tuple Config.Trace 30, Tuple Config.Swap 30, Tuple Config.Place 30, Tuple Config.Place 0 ] \(Tuple control refill) -> do
        setup <- real control
        let
          begun = start info (table info [ cpu "calm", cpu "normal", cpu "fickle" ]) (setup { settings { refill = Limited refill } }) 2
          minds = map (\player -> mindOf begun.game.setup player.seed <$> player.cpu) begun.match.players
        for_ [ begun, withoutPassing begun ] \board ->
          (run 500 minds board <#> \{ game, match } -> sum (map _.score match.players) == game.state.score) `shouldEqual` Just true
  where
  run :: Int -> Array (Maybe Mind) -> Board -> Maybe Board
  run limit minds now
    | limit == 0 = Nothing
    | otherwise = case join (minds !! now.match.turn) of
        Nothing -> Nothing
        Just mind ->
          let
            Tuple move gen = think (begin limits mind now.game.state now.match)
            moved = now { match { gen = gen } }
            turn = case move <#> \chosen -> Game.play chosen now.game of
              Just (Right events) -> advance moved { game = Game.final events now.game }
              _ -> pass moved
          in
            case turn of
              Next next -> run (limit - 1) minds next
              Finished _ done -> Just done

-- | 人の席。
human :: String -> Seat
human name = { kind: Human, name, preset: "normal", changed: Object.empty }

-- | その性格の CPU の席。
cpu :: String -> Seat
cpu preset = { kind: Cpu, name: preset, preset, changed: Object.empty }

-- | 席だけを替えた、同梱の初期値の対戦。
table :: VersusInfo -> Array Seat -> Versus
table { defaults } seats = defaults { seats = seats }

-- | パスなしの対戦にする。
withoutPassing :: Board -> Board
withoutPassing board = board { match { versus { passing = false } } }

-- | 同梱の設定と単語の一覧で始める用意。
real :: Control -> Aff Setup
real control = do
  config <- shipped
  liftEffect do
    dictionary <- readDictionary config
    easy <- readEasy config
    pure { rules: config.rules, settings: config.rules.defaults { control = control }, tiles: config.tiles, dictionary, easy }

-- | 1人60秒の持ち時間を付ける。
timed :: Setup -> Setup
timed setup = setup { settings { timeLimitSeconds = Just 60 } }

-- | 計算の限りのうち、考え方にかかわるもの。
limits :: Limits
limits =
  { budgetMs: 1000, sliceMs: 10, surveySpots: 150, replySpots: 40, budgetShare: 2, pauseShare: 4, hurryShare: 2, closingTurns: 2, plainLength: 3 }

-- | 迷わず、最も点の高い手だけを選ぶ考え方。
perfect :: Aff Thought
perfect = do
  { versus: info } <- shipped
  case thoughtOf info (cpu "master") of
    Nothing -> liftEffect (throw "master という性格がない")
    Just thought -> pure thought { depth = 0, endDepth = 0, combo = 0, whim = 0, slip = 0 }

-- | 小さな盤面と単語で始めた対戦。補充はない。
sample :: Array String -> Array String -> Aff Board
sample drawing list = do
  config <- shipped
  setup <- setupWith config.tiles config list
  let
    { game, match } = start config.versus (table config.versus [ human "あ", human "い" ]) setup 1
    board = boardOf drawing
  pure { game: game { state { board = board, supply { remaining = Limited 0, nextId = 100 } } }, match }

-- | どの操作でも手が残る、小さな盤面での対戦。参加者は seats のとおり。
cats :: Array Seat -> Aff Board
cats seats = do
  config <- shipped
  { game, match } <- sample [ "ねこいこ", "ねこぬま" ] [ "いぬ", "こま", "ねこ" ]
  let begun = start config.versus (table config.versus seats) game.setup 1
  pure { game, match: match { players = begun.match.players } }

-- | その CPU が、番の人として選ぶ手。
choice :: Thought -> Board -> Maybe Move
choice thought { game, match } = fst (think (begin limits (mindOf game.setup 1 thought) game.state match))

-- | 手を打ち、番が移った結果を返す。打てなければテストを落とす。
tried :: Move -> Board -> Aff Turn
tried move { game, match } = do
  events <- failLeft (Game.play move game)
  pure (advance { game: Game.final events game, match })

-- | 手を打った後の、次の人の番。
played :: Move -> Board -> Aff Board
played move board = tried move board >>= going

-- | 続いている対戦を取り出す。終わっていればテストを落とす。
going :: Turn -> Aff Board
going = case _ of
  Next next -> pure next
  Finished finish _ -> liftEffect (throw ("終わってしまった: " <> show finish))

-- | 終わった理由。続いていれば Nothing。
finishOf :: Turn -> Maybe Finish
finishOf = case _ of
  Next _ -> Nothing
  Finished finish _ -> Just finish

-- | 席の順の得点。
scores :: Board -> Array Int
scores = _.match >>> _.players >>> map _.score
