module Test.Core.GameSpec (spec) where

import Prelude

import Core.Board (empty, gaps, placed, put, refill, vacant)
import Core.Config (Amount(..), Control, Directions(..), Hand(..))
import Core.Config as Config
import Core.Game (Game, Move(..), final, hint, movesLeft, play, start, tick, timeUp)
import Core.Mode.Place as Place
import Core.Mode.Swap (beside, foreseen, foretell, swaps)
import Core.Random (fromSeed)
import Core.State (Event(..), Rejection(..), Setup, fresh, lined, points)
import Core.Words (PathProblem(..))
import Data.Argonaut.Decode (decodeJson, printJsonDecodeError)
import Data.Argonaut.Encode (encodeJson)
import Data.Array ((!!))
import Data.Array as Array
import Data.Bifunctor (lmap)
import Data.Either (Either(..))
import Data.Foldable (foldl, for_)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Set as Set
import Data.String (joinWith)
import Data.Tuple (Tuple(..))
import Effect.Aff (Aff, throwError)
import Effect.Exception (error)
import Effect.Class (liftEffect)
import Test.Fixture (at, boardOf, drawn, evenly, failLeft, setupWith, shipped, tilesOf)
import Test.QuickCheck ((<?>), quickCheck')
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail, shouldEqual)
import Tools.Files (readDictionary)

spec :: Spec Unit
spec = do
  describe "Core.Game のなぞる操作" do
    it "得点は、文字数の2乗×10" do
      config <- shipped
      map (points config.rules.score) [ 2, 3, 4, 5 ] `shouldEqual` [ 40, 90, 160, 250 ]

    it "最初の盤面は埋まっていて、補充は減っていない" do
      game <- flip start 1 <$> setup Config.Trace
      Array.length (placed game.state.board) `shouldEqual` 30
      game.state.supply.remaining `shouldEqual` Limited 30

    it "単語を消すと、落ちて補充され、得点が入る" do
      game <- example Config.Trace sample
      next <- move (Trace neko) game
      next.state.score `shouldEqual` 40
      Array.length (placed next.state.board) `shouldEqual` 9
      next.state.supply.remaining `shouldEqual` Limited 28
      -- 仕様書の例のとおり、落ちた「く」と「さ」がつながる
      again <- move (Trace [ at 0 2, at 1 1, at 2 1 ]) next
      again.state.score `shouldEqual` 130

    it "辞書にない語、逆読み、無効な経路を拒む" do
      game <- example Config.Trace sample
      rejection (Trace [ at 0 0, at 1 0 ]) game `shouldEqual` Just (NotInDictionary "ぬや")
      rejection (Trace (Array.reverse neko)) game `shouldEqual` Just (NotInDictionary "こね")
      rejection (Trace [ at 1 1 ]) game `shouldEqual` Just (InvalidPath TooShort)

    it "同じ単語は1度だけ。設定で繰り返しを許せる" do
      game <- example Config.Trace sample
      let used = game { state { made = [ { word: "ねこ", points: 40 } ] } }
      rejection (Trace neko) used `shouldEqual` Just (AlreadyUsed "ねこ")
      rejection (Trace neko) (used { setup { rules { allowRepeatedWords = true } } }) `shouldEqual` Nothing

    it "まだ使っていない単語を作れなくなったら終わり" do
      game <- example Config.Trace sample
      movesLeft game `shouldEqual` 2
      movesLeft (game { state { made = [ { word: "ねこ", points: 40 }, { word: "さくら", points: 90 } ] } }) `shouldEqual` 0

  describe "Core.Game の「隣と入替え」" do
    it "入れ替えてできた単語を消し、落ちてできた単語も続けて消す" do
      game <- example Config.Swap [ "とけい", "さらく", "ぬやま" ]
      let dry = game { state { supply { remaining = Limited 0 } } }
      -- 「さくら」が消えると「とけい」は落ちるだけで、もう一度並ぶ
      result <- failLeft (play (Swap (at 1 1) (at 2 1)) dry)
      map name result `shouldEqual` [ "動く", "さくら", "落ちる", "とけい", "落ちる" ]
      let next = final result dry
      next.state.score `shouldEqual` 180
      drawn next.state.board `shouldEqual` [ "...", "...", "ぬやま" ]
      movesLeft next `shouldEqual` 0

    it "単語ができない入れ替えと、隣でない入れ替えを拒む" do
      game <- example Config.Swap [ "...", "さらく", "ぬやま" ]
      rejection (Swap (at 0 0) (at 1 0)) game `shouldEqual` Just NoWord
      rejection (Swap (at 0 1) (at 1 0)) game `shouldEqual` Just NotNeighbours
      rejection (Swap (at 0 1) (at 0 2)) game `shouldEqual` Just NotNeighbours
      movesLeft game `shouldEqual` 1

    it "1度の入れ替えで縦と横に並んだ単語を、まとめて消す" do
      game <- example Config.Swap [ "さくら", "く..", "ら.." ]
      swaps game.setup game.state `shouldEqual` []
      wide <- example Config.Swap [ "さらく", "く..", "ら.." ]
      result <- failLeft (play (Swap (at 1 2) (at 2 2)) wide)
      map name (Array.take 2 result) `shouldEqual` [ "動く", "さくら" ]
      case result !! 1 of
        Just (Cleared { ids }) -> ids `shouldEqual` [ 6, 8, 7 ]
        _ -> fail "消えた駒がない"

      -- 入れ替えた「く」と「け」で、「さくら」と「とけい」が同時に並ぶ
      two <- example Config.Swap [ "さと", "けく", "らい" ]
      swappedTwo <- failLeft (play (Swap (at 0 1) (at 1 1)) two)
      map name (Array.take 2 swappedTwo) `shouldEqual` [ "動く", "さくらとけい" ]

    it "斜めと逆向きの単語も消す。縦と横だけの設定では消さない" do
      let
        only directions game = game { setup { settings { directions = directions } } }
        turn = Swap (at 0 1) (at 1 1)
      ready <- example Config.Swap [ "さ..", "くん.", "..ら" ]
      rejection turn (only Config.Straight ready) `shouldEqual` Just NoWord
      rejection turn (only Config.Diagonal ready) `shouldEqual` Nothing
      movesLeft (only Config.Diagonal ready) `shouldEqual` 1
      reversed <- example Config.Swap [ "らさく" ]
      let back = Swap (at 1 0) (at 2 0)
      rejection back (only Config.Diagonal reversed) `shouldEqual` Just NoWord
      rejection back (only Config.AllWays reversed) `shouldEqual` Nothing

    it "繰り返しを許す設定でも、連鎖は止まる" do
      game <- example Config.Swap [ "さらく" ]
      let
        endless = game
          { setup { rules { allowRepeatedWords = true }, tiles { tiles = evenly [ "さ" ] } }
          , state { supply { remaining = Unlimited } }
          }
      result <- failLeft (play (Swap (at 1 0) (at 2 0)) endless)
      Array.length result `shouldEqual` 3

    it "打たずに見積もった単語は、補充なしで打ったときの単語と、連鎖の先まで同じになる" do
      config <- shipped
      -- 文字を3種類に絞り、連鎖が続きやすくする
      plain <- setupWith (tilesOf [ "あ", "い", "う" ]) config [ "あいあ", "あいう", "いいい", "いうあい", "うあう", "ううい" ]
      -- 読む向き、残す設定、繰り返しの組み合わせを、どれも同じ回数だけ試す
      for_ [ Straight, Diagonal, AllWays ] \directions -> for_ [ false, true ] \keep -> for_ [ false, true ] \repeated ->
        liftEffect $ quickCheck' 10 \seed -> do
          let
            ready = plain { settings { directions = directions, keep = keep }, rules { allowRepeatedWords = repeated } }
            -- 欠けたマスと、駒の足りない空きもある盤面。始めから並んでいる単語も残っている
            blank = empty { size: { columns: 7, rows: 9 }, missing: [ at 2 3, at 2 4, at 5 0 ] }
            filled = refill ready.tiles.tiles blank { remaining: Limited 55, nextId: 0, gen: fromSeed seed }
            state = (fresh ready filled.board filled.supply) { made = [ { word: "あいあ", points: 0 } ] }
            guess = foretell ready state
            after a b = case play (Swap a b) { setup: ready, state } of
              Left _ -> Nothing
              Right events -> Just (final events { setup: ready, state }).state
            real a b = maybe [] (map _.word <<< Array.drop 1 <<< _.made) (after a b)
            wrong = do
              { pos: a } <- placed state.board
              b <- beside a
              -- 打った後の盤面と得点も、盤面を作らずに求めたもの(foreseen)と同じになる
              if guess a b == real a b && foreseen ready state a b == after a b then [] else [ { a, b, guessed: guess a b, made: real a b } ]
          wrong == [] <?> show { seed, keep, repeated, wrong }

  describe "Core.Game の置く操作" do
    it "最初は半分のマスと5個の手持ちで始め、補充は減っていない" do
      game <- flip start 1 <$> setup Config.Place
      Array.length (placed game.state.board) `shouldEqual` 15
      Array.length game.state.hand `shouldEqual` 5
      game.state.supply.remaining `shouldEqual` Limited 30

    it "始めに置いてある駒の割合を選べる。端数は切り捨て、少なくとも1個は置く" do
      prepared <- setup Config.Place
      let
        begin board shape filled = (start prepared { settings { board = board, shape = shape, place { filled = filled } } } 1).state.board
        counts board shape = map (Array.length <<< placed <<< begin board shape) [ 0, 5, 20, 50 ]
      counts { columns: 5, rows: 6 } Nothing `shouldEqual` [ 0, 1, 6, 15 ]
      -- 16マスの5%は1個に満たないが、1個は置く
      counts { columns: 4, rows: 4 } Nothing `shouldEqual` [ 0, 1, 3, 8 ]
      -- 欠けたマスは数えない。凸の5×6は26マス
      counts { columns: 5, rows: 6 } (Just "convex") `shouldEqual` [ 0, 1, 5, 13 ]

    it "置かずに見積もった単語は、置いたときの単語と、順まで同じになる" do
      config <- shipped
      plain <- setupWith (tilesOf [ "あ", "い", "う" ]) config [ "あい", "あいあ", "あいう", "いいい", "いうあい", "うあう", "うう", "ううい" ]
      for_ [ Straight, Diagonal, AllWays ] \directions -> for_ [ false, true ] \keep -> for_ [ false, true ] \repeated ->
        liftEffect $ quickCheck' 10 \seed -> do
          let
            ready = plain
              { settings { control = Config.Place, directions = directions, keep = keep, refill = Limited 0, place { minWordLength = 2 } }
              , rules { allowRepeatedWords = repeated }
              }
            blank = empty { size: { columns: 7, rows: 7 }, missing: [ at 2 3, at 5 0 ] }
            -- 下の6段だけを埋め、市松に近い形に間引いて、置ける所をあちこちに作る
            filled = refill ready.tiles.tiles blank { remaining: Limited 40, nextId: 0, gen: fromSeed seed }
            sparse = foldl (\board pos -> put pos Nothing board) filled.board
              (Array.filter (\pos -> (pos.column * 2 + pos.row) `mod` 5 == 0) (map _.pos (placed filled.board)))
            state = (fresh ready sparse filled.supply { remaining = Limited 9 }) { made = [ { word: "あいあ", points: 0 } ] }
            real letter pos = case play (Write letter pos) { setup: ready, state } of
              Left _ -> []
              Right events -> map _.word (Array.drop 1 (final events { setup: ready, state }).state.made)
            wrong = do
              pos <- gaps sparse
              { letter } <- ready.tiles.tiles
              let guessed = Place.foretell ready state pos letter
              if guessed == real letter pos then [] else [ { pos, letter, guessed, made: real letter pos } ]
          wrong == [] <?> show { seed, keep, repeated, wrong }

    it "仕掛けのマスがあっても、置かずに見積もった単語は、置いたときの単語と同じになる" do
      config <- shipped
      plain <- setupWith (tilesOf [ "あ", "い", "う" ]) config [ "あい", "あいあ", "あいう", "いいい", "いうあい", "うあう", "うう", "ううい" ]
      for_ [ false, true ] \keep -> liftEffect $ quickCheck' 10 \seed -> do
        let
          ready = plain { settings { control = Config.Place, keep = keep, shift = true, rotate = true, place { minWordLength = 2 } } }
          state = (start ready seed).state
          real tile pos = case play (Place tile.id pos) { setup: ready, state } of
            Left _ -> []
            Right events -> map _.word (final events { setup: ready, state }).state.made
          wrong = do
            { pos } <- state.marks
            tile <- state.hand
            let guessed = Place.foretell ready state pos tile.letter
            if guessed == real tile pos then [] else [ { pos, tile, guessed, made: real tile pos } ]
        wrong == [] <?> show { seed, keep, wrong: map _.pos wrong }

    it "仕掛けのマスは空きマスに作り、使わない設定では盤面も手持ちも変わらない" do
      prepared <- setup Config.Place
      let
        usual = (start prepared 1).state
        tricky = (start prepared { settings { shift = true, rotate = true } } 1).state
      usual.marks `shouldEqual` []
      drawn tricky.board `shouldEqual` drawn usual.board
      Array.length tricky.marks `shouldEqual` 6
      Array.all (\mark -> vacant tricky.board mark.pos) tricky.marks `shouldEqual` true
      Array.length (Array.nub (map _.pos tricky.marks)) `shouldEqual` 6

    it "手持ちの数を選べ、全文字を1個ずつ持って始めることもできる" do
      prepared <- setup Config.Place
      let begin hand = start prepared { settings { place { hand = hand } } } 1
      Array.length (begin (Drawn 64)).state.hand `shouldEqual` 64
      let every = (begin OneEach).state
      map _.letter every.hand `shouldEqual` map _.letter prepared.tiles.tiles
      -- 番号は、盤面の駒とも、これから引く駒とも重ならない
      let ids = map _.id every.hand <> map _.tile.id (placed every.board)
      Array.length (Array.nub ids) `shouldEqual` Array.length ids
      Array.all (_ < every.supply.nextId) ids `shouldEqual` true

    it "全文字を1個ずつ持つときは、補充がなくても手持ちを置き、使った駒は増えない" do
      prepared <- setup Config.Place
      let game = start prepared { settings { refill = Limited 0, place { hand = OneEach } } } 1
      tile <- maybe (throwError (error "手持ちがない")) pure (Array.head game.state.hand)
      pos <- maybe (throwError (error "空きがない")) pure (Array.head (gaps game.state.board))
      next <- move (Place tile.id pos) game
      Array.length next.state.hand `shouldEqual` (Array.length game.state.hand - 1)

    it "最短を2文字にすると、2文字の単語も消える" do
      game <- example Config.Place [ "ね.", ".." ]
      let ready shortest = game { setup { settings { place { minWordLength = shortest } } }, state { hand = [ { id: 90, letter: "こ" } ] } }
      two <- move (Place 90 (at 1 1)) (ready 2)
      two.state.score `shouldEqual` 40
      three <- move (Place 90 (at 1 1)) (ready 3)
      three.state.score `shouldEqual` 0

    it "置いてできた単語だけを消し、落とさず、手持ちを1個足す" do
      game <- example Config.Place [ "とけい", "さ.ら", "..." ]
      let ready = game { state { hand = [ { id: 90, letter: "く" }, { id: 91, letter: "ま" } ] } }
      next <- move (Place 90 (at 1 1)) ready
      drawn next.state.board `shouldEqual` [ "とけい", "...", "..." ]
      next.state.score `shouldEqual` 90
      map _.id next.state.hand `shouldEqual` [ 91, 100 ]
      next.state.supply.remaining `shouldEqual` Limited 29

    it "補充なしでは手持ちがなく、最初の空きマスと同じ数の好きな文字を置いたら終わる" do
      prepared <- setup Config.Place
      let
        begin shape = start prepared { settings { refill = Limited 0, shape = shape } } 1
        playOut game = maybe game playOut do
          pos <- Array.head (gaps game.state.board)
          if movesLeft game == 0 then Nothing
          else case play (Write "さ" pos) game of
            Left _ -> Nothing
            Right events -> Just (final events game)
      (begin Nothing).state.hand `shouldEqual` []
      movesLeft (begin Nothing) `shouldEqual` 15
      -- 凸の5×6は26マス。半分に駒を置く
      movesLeft (begin (Just "convex")) `shouldEqual` 13
      movesLeft (playOut (begin Nothing)) `shouldEqual` 0
      movesLeft (start prepared { settings { refill = Limited 0 }, rules { modes { place { lettersPerGap = 0.5 } } } } 1) `shouldEqual` 7

    it "好きな文字で横と縦に1語ずつ作れ、得点を合わせて同時に消える" do
      game <- example Config.Place [ "さく.", "..く", "..だ" ]
      let
        ready = game
          { setup { settings { refill = Limited 0 }, tiles { tiles = evenly [ "ん", "ら" ] } }
          , state { supply { remaining = Limited 5 } }
          }
        letter = Write "ら" (at 2 2)
      cleared <- move letter ready
      drawn cleared.state.board `shouldEqual` [ "...", "...", "..." ]
      map _.word cleared.state.made `shouldEqual` [ "さくら", "らくだ" ]
      cleared.state.score `shouldEqual` 180
      movesLeft cleared `shouldEqual` 4
      map (_.hint) (hint ready) `shouldEqual` Just { cells: [ at 2 2 ], tile: Nothing, letter: Just "ら" }

    it "手持ちを1個置いて、縦、横、斜め、逆向きの単語をまとめて作れる" do
      game <- example Config.Place [ "さ.さ", ".く.", "と.." ]
      let
        ready = game { setup { settings { place { minWordLength = 2 } } }, state { hand = [ { id: 90, letter: "ら" } ] } }
      -- 左下へ読む「さくら」は駒の上に来ないので、右下の「さくら」だけが並ぶ
      one <- move (Place 90 (at 2 0)) ready
      map _.word one.state.made `shouldEqual` [ "さくら" ]
      drawn one.state.board `shouldEqual` [ "..さ", "...", "と.." ]
      -- 「さくら」は左上から右下へ、「らくだ」は右から左へ読む
      star <- example Config.Place [ "さ....", ".く...", "だく.とけ" ]
      crossed <- move (Place 90 (at 2 0)) (star { state { hand = [ { id: 90, letter: "ら" } ] } })
      map _.word crossed.state.made `shouldEqual` [ "さくら", "らくだ" ]
      crossed.state.score `shouldEqual` 180
      drawn crossed.state.board `shouldEqual` [ ".....", ".....", "...とけ" ]

    it "駒にない文字と、駒のあるマスや盤の外には書けない" do
      game <- example Config.Place [ "と.", ".." ]
      rejection (Write "ア" (at 0 0)) game `shouldEqual` Just CannotPlace
      rejection (Write "ん" (at 0 1)) game `shouldEqual` Just CannotPlace
      rejection (Write "ん" (at 9 0)) game `shouldEqual` Just CannotPlace

    it "欠けたマスには置けず、並びもそこで切れる" do
      game <- example Config.Place [ "さく×ら", "...." ]
      let ready = game { state { hand = [ { id: 90, letter: "ら" } ] } }
      rejection (Place 90 (at 2 1)) ready `shouldEqual` Just CannotPlace

    it "単語ができなくても置けて、駒のあるマスと盤の外には置けない" do
      game <- example Config.Place [ "と.", ".." ]
      let ready = game { state { hand = [ { id: 90, letter: "く" } ] } }
      next <- move (Place 90 (at 0 0)) ready
      drawn next.state.board `shouldEqual` [ "と.", "く." ]
      rejection (Place 90 (at 0 1)) ready `shouldEqual` Just CannotPlace
      rejection (Place 90 (at 5 0)) ready `shouldEqual` Just CannotPlace
      rejection (Place 7 (at 0 0)) ready `shouldEqual` Just CannotPlace

    it "手持ちか空きマスがなくなったら終わり" do
      game <- example Config.Place [ "と.", ".." ]
      movesLeft (game { state { hand = [] } }) `shouldEqual` 0
      full <- example Config.Place [ "とけ", "いら" ]
      movesLeft (full { state { hand = [ { id: 90, letter: "く" } ] } }) `shouldEqual` 0

  describe "Core.Game に共通の性質" do
    it "どの操作でも、同じ種と手順から同じ結果になり、最初の盤面に単語が並ばない" do
      games <- traverseControls
      liftEffect $ quickCheck' 20 \seed picks ->
        let
          check prepared =
            let
              begin = start prepared seed
              ended = foldl step begin (picks :: Array Int)
              again = foldl step (start prepared seed) picks
              hasWord = lined prepared begin.state
            in
              ended.state.board == again.state.board
                && ended.state.score == again.state.score
                && (prepared.settings.control == Config.Trace || not hasWord)
        in
          Array.all check games <?> show { seed, picks }

    it "駒を残す設定では、どの操作でも盤面から駒が減らず、同じ単語は2度数えない" do
      let keeping game = game { setup { settings { keep = true } } }
      trace <- keeping <$> example Config.Trace sample
      traced <- move (Trace neko) trace
      traced.state.board `shouldEqual` trace.state.board
      traced.state.score `shouldEqual` 40
      -- 単語になった駒だけを覚え、次の単語の分を足していく
      trace.state.joined `shouldEqual` Set.empty
      traced.state.joined `shouldEqual` Set.fromFoldable [ 4, 5 ]
      again <- move (Trace [ at 0 2, at 1 2, at 2 2 ]) traced
      again.state.joined `shouldEqual` Set.fromFoldable [ 4, 5, 6, 7, 8 ]
      rejection (Trace neko) traced `shouldEqual` Just (AlreadyUsed "ねこ")
      swap <- keeping <$> example Config.Swap [ "さらく", "いぬま" ]
      swappedOnce <- move (Swap (at 1 1) (at 2 1)) swap
      drawn swappedOnce.state.board `shouldEqual` [ "さくら", "いぬま" ]
      swappedOnce.state.joined `shouldEqual` Set.fromFoldable [ 3, 4, 5 ]
      swappedOnce.state.supply.remaining `shouldEqual` Limited 30
      place <- keeping <$> example Config.Place [ "さく.", "..く", "..だ" ]
      placedOnce <- move (Place 90 (at 2 2)) (place { state { hand = [ { id: 90, letter: "ら" } ] } })
      drawn placedOnce.state.board `shouldEqual` [ "さくら", "..く", "..だ" ]
      map _.word placedOnce.state.made `shouldEqual` [ "さくら", "らくだ" ]
      placedOnce.state.score `shouldEqual` 180
      placedOnce.state.joined `shouldEqual` Set.fromFoldable [ 2, 5, 6, 7, 90 ]
      -- 消す設定では、番号の駒が盤面からなくなるので、覚えない
      vanished <- move (Trace neko) =<< example Config.Trace sample
      vanished.state.joined `shouldEqual` Set.empty

    it "64×64でも、本物の単語の一覧で、単語の並ばない盤面から始まる" do
      config <- shipped
      dictionary <- liftEffect (readDictionary config)
      for_ [ Config.Swap, Config.Place ] \control -> for_ [ Nothing, Just "bumpy" ] \shape -> do
        let
          prepared =
            { rules: config.rules
            , settings: config.rules.defaults { control = control, shape = shape, board = { columns: 64, rows: 64 }, place { minWordLength = 2 } }
            , tiles: config.tiles
            , dictionary
            , easy: Set.empty
            }
          game = start prepared 1
          tiles = Array.length (placed game.state.board)
          room = 64 * 64 - Array.length game.state.board.missing
        lined prepared game.state `shouldEqual` false
        (movesLeft game > 0) `shouldEqual` true
        -- 「置く」では、2文字の単語を8方向に避けても、選んだ割合のとおりに半分まで置ける
        tiles `shouldEqual` (if control == Config.Swap then room else room / 2)

    it "小さな盤面でも、本物の単語の一覧で、選んだ割合のとおりの数を置いて始まる" do
      config <- shipped
      dictionary <- liftEffect (readDictionary config)
      for_ [ 4, 5, 8 ] \side -> for_ [ 5, 35, 50 ] \filled -> do
        let
          settings = config.rules.defaults { control = Config.Place, board = { columns: side, rows: side }, place { minWordLength = 2, filled = filled } }
          prepared = { rules: config.rules, settings, tiles: config.tiles, dictionary, easy: Set.empty }
          states = map (_.state <<< start prepared) (Array.range 1 10)
        map (Array.length <<< placed <<< _.board) states `shouldEqual` Array.replicate 10 (max 1 (side * side * filled / 100))
        Array.any (lined prepared) states `shouldEqual` false

  describe "Core.Game の時計" do
    it "経過した分だけ減り、0で時間切れになる" do
      prepared <- setup Config.Trace
      let game = start prepared { settings { timeLimitSeconds = Just 1 } } 1
      (tick 400 game).state.timeLeftMs `shouldEqual` Just 600
      timeUp (tick 999 game) `shouldEqual` false
      timeUp (tick 400 (tick 700 game)) `shouldEqual` true

    it "制限時間がなければ、時間切れにならない" do
      game <- flip start 1 <$> setup Config.Trace
      timeUp (tick 1000000 game) `shouldEqual` false

  describe "Core.Game のヒント" do
    it "なぞる操作では、やさしい語を先に選び、最初の2文字を示す" do
      game <- example Config.Trace sample
      let shown easy = map (_.hint) (hint game { setup { easy = Set.fromFoldable easy } })
      shown [ "ねこ" ] `shouldEqual` Just { cells: neko, tile: Nothing, letter: Nothing }
      shown [ "さくら" ] `shouldEqual` Just { cells: [ at 0 2, at 1 2 ], tile: Nothing, letter: Nothing }

    it "「隣と入替え」では、入れ替えると単語ができる2つを示す" do
      game <- example Config.Swap [ "さらく", "いぬま" ]
      map (_.hint) (hint game) `shouldEqual` Just { cells: [ at 1 1, at 2 1 ], tile: Nothing, letter: Nothing }

    it "置く操作では、手持ちの駒と置き場所を示す" do
      game <- example Config.Place [ "さく.", "..." ]
      map (_.hint) (hint game { state { hand = [ { id: 50, letter: "ま" }, { id: 51, letter: "ら" } ] } })
        `shouldEqual` Just { cells: [ at 2 1 ], tile: Just 51, letter: Nothing }

    it "形のある盤面でも、最初の駒は欠けたマスに入らない" do
      games <- traverseControls
      for_ games \prepared -> for_ prepared.rules.shapes \shape -> do
        let game = start prepared { settings { shape = Just shape.id } } 3
        Array.length (Array.filter (\{ pos } -> Array.elem pos game.state.board.missing) (placed game.state.board)) `shouldEqual` 0
        when (Array.null game.state.board.missing) (fail "欠けたマスがない")

    it "使うと1回減り、0回では出ない。出せるものがなければ減らない" do
      game <- example Config.Trace sample
      let left count = map (_.game.state.hintsLeft) (hint game { state { hintsLeft = count } })
      left (Limited 3) `shouldEqual` Just (Limited 2)
      left Unlimited `shouldEqual` Just Unlimited
      left (Limited 0) `shouldEqual` Nothing
      place <- example Config.Place [ "ぬ.", ".." ]
      map (_.hint) (hint place) `shouldEqual` Nothing

  describe "Core.State の保存" do
    it "JSON にして読み戻すと、同じ続きになる" do
      games <- map (flip start 7) <$> traverseControls
      for_ games \game -> do
        let used = tick 5 game { state { timeLeftMs = Just 60000 } }
        state <- failLeft (lmap printJsonDecodeError (decodeJson (encodeJson used.state)))
        when (state /= used.state) (fail "読み戻した状態が違う")
        when (step game 0 # \next -> next.state /= (step game { state = state { timeLeftMs = game.state.timeLeftMs } } 0).state)
          (fail "続きが違う")
  where
  -- 「さくら」と「ねこ」が作れる盤面と、「ねこ」のつなぎ方
  sample = [ "さくら", "いねこ", "ぬやま" ]
  neko = [ at 1 1, at 2 1 ]

  name = case _ of
    Moved _ -> "動く"
    Cleared { made } -> joinWith "" (map _.word made)
    Settled _ -> "落ちる"

  rejection chosen game = case play chosen game of
    Left problem -> Just problem
    Right _ -> Nothing

  move :: Move -> Game -> Aff Game
  move chosen game = flip final game <$> failLeft (play chosen game)

  -- できる手から1つ選んで進める
  step :: Game -> Int -> Game
  step game n = fromMaybe game do
    chosen <- case game.setup.settings.control of
      Config.Trace -> Just (Trace [ at (n `mod` 5) 0, at ((n + 1) `mod` 5) 0 ])
      Config.Swap -> swaps game.setup game.state !! 0 <#> \(Tuple a b) -> Swap a b
      Config.Place -> do
        tile <- game.state.hand !! (n `mod` 5)
        pos <- Array.head (gaps game.state.board)
        pure (Place tile.id pos)
    case play chosen game of
      Left _ -> Nothing
      Right events -> Just (final events game)

  setup :: Control -> Aff Setup
  setup control = do
    config <- shipped
    prepared <- setupWith config.tiles config [ "さくら", "とけい", "ねこ", "らくだ" ]
    pure prepared { settings { control = control } }

  traverseControls = do
    trace <- setup Config.Trace
    swap <- setup Config.Swap
    place <- setup Config.Place
    -- 作れる入れ替えのある盤面がすぐ見つかるよう、文字を絞る
    let few = evenly [ "さ", "く", "ら", "と" ]
    pure [ trace, swap { tiles { tiles = few } }, place { tiles { tiles = few } } ]

  example :: Control -> Array String -> Aff Game
  example control lines = do
    prepared <- setup control
    let begin = start prepared { tiles { tiles = evenly [ "ん" ] } } 1
    pure begin { state { board = boardOf lines, supply { nextId = 100 } } }
