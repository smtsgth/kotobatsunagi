module Test.Core.ConfigSpec (spec) where

import Prelude

import Core.Config (Amount(..), Control(..), Hand(..), boardShape, mixedDesign, offers, tilesFor)
import Core.Config.Parse (ConfigError(..), Problem(..), Sources, parseConfig, parseRules, parseTiles, parseUi)
import Core.Dictionary as Dictionary
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Int as Int
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.Number (pow)
import Data.String (Pattern(..), Replacement(..), contains, drop, replace, take)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Node.Encoding (Encoding(..))
import Node.FS.Sync (readTextFile)
import Test.Fixture (at, shipped, sources)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (fail, shouldEqual, shouldSatisfy)
import Tools.Files (readDictionary, readPublic)

spec :: Spec Unit
spec = describe "Core.Config" do
  it "同梱の設定と単語の一覧をすべて読める" do
    config <- shipped
    void (liftEffect (readDictionary config))

  it "背景、盤面、駒の柄の絵が、すべてある" do
    config <- shipped
    let images = Array.mapMaybe _.image config.backgrounds <> map _.image config.surfaces <> map _.image config.designs
    for_ images \path -> do
      drawing <- liftEffect (readPublic path)
      drawing `shouldSatisfy` contains (Pattern "<svg")

  it "やさしい語は、すべて単語の一覧にある" do
    config <- shipped
    easy <- liftEffect (readPublic config.dictionary.easyWordList)
    dictionary <- liftEffect (readDictionary config)
    let list = Dictionary.lines easy
    Array.length list `shouldSatisfy` (_ > 0)
    Array.filter (not <<< Dictionary.contains dictionary) list `shouldEqual` []

  it "補充の無制限は、制限時間があるときだけ認める" do
    { rules } <- shipped
    let endless = rules.defaults { refill = Unlimited }
    offers rules rules.defaults `shouldEqual` true
    offers rules endless `shouldEqual` false
    offers rules (endless { timeLimitSeconds = Just 60 }) `shouldEqual` true
    offers rules (rules.defaults { hints = Limited 99 }) `shouldEqual` false

  it "盤面は縦横それぞれ4から64まで、手持ちは64個までと全文字1個ずつを選べる" do
    { rules } <- shipped
    let
      sized columns rows = offers rules (rules.defaults { board = { columns, rows } })
      holding hand = offers rules (rules.defaults { control = Place, place { hand = hand } })
    map (sized 4) [ 3, 4, 64, 65 ] `shouldEqual` [ false, true, true, false ]
    map (\columns -> sized columns 64) [ 3, 37, 64, 65 ] `shouldEqual` [ false, true, true, false ]
    map holding [ Drawn 0, Drawn 1, Drawn 64, Drawn 65, OneEach ] `shouldEqual` [ false, true, true, false, true ]
    offers rules (rules.defaults { control = Place, place { minWordLength = 2 } }) `shouldEqual` true

  it "始めに置いてある駒は、盤面の5%から50%まで1%ずつ選べる" do
    { rules } <- shipped
    let filling percent = offers rules (rules.defaults { control = Place, place { filled = percent } })
    map filling [ 4, 5, 6, 49, 50, 51 ] `shouldEqual` [ false, true, true, true, true, false ]

  it "描いていない大きさの形は、引き伸ばして作る" do
    { rules } <- shipped
    let
      missing shape columns rows = (boardShape rules (rules.defaults { shape = Just shape, board = { columns, rows } })).missing
    -- 4×4の絵を、そのまま横に2倍、縦に2倍する
    Array.sort (missing "convex" 8 4) `shouldEqual` Array.sort
      [ at 0 3, at 1 3, at 6 3, at 7 3, at 0 2, at 1 2, at 6 2, at 7 2 ]
    -- どの大きさでも、欠けができて、駒の入るマスのほうが多い
    for_ (map _.id rules.shapes) \id -> for_ [ 4, 7, 20, 64 ] \columns -> for_ [ 4, 5, 33, 64 ] \rows -> do
      let lost = Array.length (missing id columns rows)
      (lost > 0 && lost * 2 < columns * rows) `shouldEqual` true

  it "単語の一覧に、除外する語が入っていない" do
    config <- shipped
    excluded <- liftEffect (readTextFile UTF8 "dict/exclude.txt")
    dictionary <- liftEffect (readDictionary config)
    Array.filter (Dictionary.contains dictionary) (Dictionary.lines excluded) `shouldEqual` []

  it "項目の不足を、項目名つきで拒む" $
    rejects parseRules _.rules "\"maxWordLength\": 8," "" "maxWordLength" (_ == Absent)

  it "型違いを、項目名つきで拒む" $
    rejects parseRules _.rules "\"exponent\": 2" "\"exponent\": \"2\"" "score.exponent" isWrongType

  it "小数を整数として読まない" $
    rejects parseRules _.rules "\"exponent\": 2" "\"exponent\": 2.5" "score.exponent" isWrongType

  it "範囲外を、項目名つきで拒む" $
    rejects parseRules _.rules "\"columns\": 5, \"rows\": 6 }," "\"columns\": 0, \"rows\": 6 }," "defaults.board.columns" isOutOfRange

  it "最短が最長を超える設定を拒む" $
    rejects parseRules _.rules "\"maxWordLength\": 8" "\"maxWordLength\": 1" "defaults.minWordLength" isOutOfRange

  it "選択肢にない初期値を拒む" $
    rejects parseRules _.rules "\"refill\": 30," "\"refill\": 31," "defaults.refill" isOutOfRange

  it "制限時間なしで補充を無制限にする設定を拒む" $
    rejects parseRules _.rules "\"refill\": 30," "\"refill\": \"unlimited\"," "defaults.refill" isOutOfRange

  it "段の長さが違う形、つながらない形、足りない大きさの形を拒む" do
    let convex = ".##./.##./####/####"
    rejects parseRules _.rules convex ".##./.##/####/####" "shapes.1番目.drawings.1番目" isOutOfRange
    rejects parseRules _.rules convex ".##./..../####/####" "shapes.1番目.drawings.1番目" isOutOfRange
    -- 最も小さい盤面に収まる絵がなくなる
    rejects parseRules _.rules convex ".##../.##../#####/#####" "shapes" isOutOfRange
    rejects parseRules _.rules "null, \"convex\"" "null, \"round\"" "choices.shape" isOutOfRange

  it "どの背景の色でも、文字が読める明暗の差がある" do
    { backgrounds } <- shipped
    let
      cream = "#fff3dc"
      faint = Array.filter
        (\{ color, panel, ink, button } -> contrast ink color < 4.5 || contrast ink panel < 4.5 || contrast button cream < 4.5)
        backgrounds
    Array.length backgrounds `shouldEqual` 26
    -- 明るい背景は15種類。文字の方が濃い
    Array.length (Array.filter (\{ color, ink } -> luminance color > luminance ink) backgrounds) `shouldEqual` 15
    map _.id faint `shouldEqual` []

  it "絵のある濃い背景には、どれも同じ柄の明るい背景がある" do
    { backgrounds } <- shipped
    let
      isDark { color, ink } = luminance color < luminance ink
      hasLight { id } = Array.any (\other -> other.id == id <> "-light" && not (isDark other)) backgrounds
      drawn = Array.filter (\background -> isDark background && isJust background.image) backgrounds
    Array.length drawn `shouldEqual` 10
    map _.id (Array.filter (not <<< hasLight) drawn) `shouldEqual` []

  it "盤面の柄は、木目のほかに10種類あり、どれも縁の色が明るい" do
    { surfaces } <- shipped
    Array.length surfaces `shouldEqual` 11
    map _.id (Array.filter (\{ rim } -> luminance rim < 0.4) surfaces) `shouldEqual` []

  it "駒の柄は10種類あり、どの色でも文字が読める" do
    { designs } <- shipped
    Array.length designs `shouldEqual` 10
    Array.filter (\{ color } -> contrast "#24150c" color < 7.0) designs `shouldEqual` []

  it "柄を取り混ぜても、すぐに選べる大きさの盤面では、始めの駒の上下に同じ柄が並ばない" do
    { rules, ui, designs } <- shipped
    let
      design = mixedDesign { designs: Array.length designs, designShift: ui.designShift }
      -- 番号は、下の段から、左から順に付くので、すぐ上の駒の番号は、列の数だけ大きい
      repeats { columns, rows } = Array.any (\id -> design id == design (id + columns)) (Array.range 0 (columns * (rows - 1) - 1))
    Array.filter repeats rules.choices.board.presets `shouldEqual` []

  it "小さい「っゃゅょ」を使わなければ、駒と文字を選ぶ一覧から除き、大きい「つやゆよ」は残す" do
    { rules, tiles } <- shipped
    let
      used = tilesFor (rules.defaults { small = true }) tiles
      plain = tilesFor (rules.defaults { small = false }) tiles
      holds letter = Array.any (\tile -> tile.letter == letter)
      keys page = Array.any (contains (Pattern "ょ")) page.rows
    map (holds <@> used.tiles) [ "っ", "ゃ", "ゅ", "ょ", "つ", "よ" ] `shouldEqual` [ true, true, true, true, true, true ]
    map (holds <@> plain.tiles) [ "っ", "ゃ", "ゅ", "ょ", "つ", "よ" ] `shouldEqual` [ false, false, false, false, true, true ]
    (Array.length used.tiles - Array.length plain.tiles) `shouldEqual` 4
    Array.any keys used.keyboard `shouldEqual` true
    -- 空いた右端の列は残らない
    map _.label plain.keyboard `shouldEqual` [ "あいう", "゛゜" ]
    map _.rows (Array.last plain.keyboard) `shouldEqual` Just [ "がざだばぱ", "ぎじぢびぴ", "ぐずづぶぷ", "げぜでべぺ", "ごぞどぼぽ" ]

  it "同梱の単語の一覧は、小さい「っゃゅょ」と大きい「つやゆよ」を区別する" do
    config <- shipped
    dictionary <- liftEffect (readDictionary config)
    map (Dictionary.contains dictionary) [ "きゃく", "きやく", "びょういん", "びよういん", "がっこう" ] `shouldEqual` [ true, true, true, true, true ]
    map (Dictionary.contains dictionary) [ "しやしん", "がつこう", "きやつぷ" ] `shouldEqual` [ false, false, false ]

  it "知らない操作の名前を拒む" $
    rejects parseRules _.rules "\"control\": \"trace\"" "\"control\": \"shake\"" "defaults.control" isOutOfRange

  it "文字を選ぶ一覧に、足りない文字や重なる文字があれば拒む" do
    rejects parseTiles _.tiles "\"がざだばぱっ\"" "\"がざだば・っ\"" "keyboard" isOutOfRange
    rejects parseTiles _.tiles "\"がざだばぱっ\"" "\"がざだばばぱっ\"" "keyboard" isOutOfRange

  it "駒の文字が2文字なら拒む" $
    rejects parseTiles _.tiles "\"letter\": \"あ\"" "\"letter\": \"ああ\"" "tiles.1番目.letter" isOutOfRange

  it "複数のファイルの誤りをまとめて返す" do
    files <- sources
    case parseConfig files { rules = "{", text = "{}" } of
      Left errors -> Array.length errors `shouldEqual` 2
      Right _ -> fail "誤りを見つけられなかった"

  it "src/limits.json の限りを超える値を拒む" do
    rejects parseUi _.ui "\"hitRadius\": 0.44" "\"hitRadius\": 0.51" "hitRadius" isOutOfRange
    rejects parseRules _.rules "\"exponent\": 2" "\"exponent\": 6" "score.exponent" isOutOfRange
    -- すべてのマスを埋めると、駒を置く所がなくなる
    rejects parseRules _.rules "\"most\": 50" "\"most\": 100" "choices.place.filled.most" isOutOfRange
  where
  -- 明暗の差(WCAG 2 のコントラスト比)。4.5 以上なら、ふつうの大きさの文字が読める
  contrast a b = (max (luminance a) (luminance b) + 0.05) / (min (luminance a) (luminance b) + 0.05)
  -- 色の明るさ。「#rrggbb」の3色を、目の感じ方に合わせた重みで足す
  luminance color = 0.2126 * channel 1 color + 0.7152 * channel 3 color + 0.0722 * channel 5 color
  channel start color = maybe 0.0 (linear <<< (_ / 255.0) <<< Int.toNumber)
    (Int.fromStringAs Int.hexadecimal (take 2 (drop start color)))
  linear value = if value <= 0.04045 then value / 12.92 else pow ((value + 0.055) / 1.055) 2.4

  isWrongType = case _ of
    WrongType _ -> true
    _ -> false
  isOutOfRange = case _ of
    OutOfRange _ -> true
    _ -> false

  rejects
    :: forall a
     . (String -> Either ConfigError a)
    -> (Sources -> String)
    -> String
    -> String
    -> String
    -> (Problem -> Boolean)
    -> Aff Unit
  rejects parser pick from to field expected = do
    source <- pick <$> sources
    source `shouldSatisfy` contains (Pattern from)
    case parser (replace (Pattern from) (Replacement to) source) of
      Right _ -> fail "誤りを見つけられなかった"
      Left (ConfigError at problem) -> do
        at.field `shouldEqual` field
        unless (expected problem) (fail (show (ConfigError at problem)))
