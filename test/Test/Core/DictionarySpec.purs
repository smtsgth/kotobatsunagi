module Test.Core.DictionarySpec (spec) where

import Prelude

import Core.Dictionary (DictionaryError(..), contains, hasPrefix, letterCount, normalize, only, parse, places, words)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (isJust)
import Data.String (Pattern(..), joinWith, stripPrefix)
import Data.Tuple (Tuple(..))
import Effect.Class (liftEffect)
import Foreign.Object as Object
import Test.Fixture (failLeft, shipped, tilesOf)
import Test.QuickCheck ((<?>), quickCheck)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)

spec :: Spec Unit
spec = describe "Core.Dictionary" do
  it "小さい文字を大きい文字に直し、濁点は残す" do
    config <- shipped
    normalize config.tiles "きゃべつ" `shouldEqual` "きやべつ"
    normalize config.tiles "がっこう" `shouldEqual` "がつこう"

  it "2つに割れやすい漢字も1文字として扱う" do
    let tiles = tilesOf [ "𠮷", "野" ]
    map words (parse tiles "𠮷野\n") `shouldEqual` Right [ "𠮷野" ]
    normalize (tiles { enlarge = Object.fromFoldable [ Tuple "𠮷" "吉" ] }) "𠮷野" `shouldEqual` "吉野"

  it "文字数を、2つに割れやすい漢字も1文字と数える" do
    map letterCount [ "", "あい", "𠮷野", "野𠮷𠮷" ] `shouldEqual` [ 0, 2, 2, 3 ]

  it "条件に合う語だけを残し、語の位置を探せる" do
    dictionary <- failLeft (parse (tilesOf [ "あ", "い", "う" ]) "あ\nあい\nいう\nう")
    let some = only (\index word -> index > 0 && word /= "いう") dictionary
    words some `shouldEqual` [ "あい", "う" ]
    map (contains some) [ "あ", "あい", "いう", "う" ] `shouldEqual` [ false, true, false, true ]
    hasPrefix some "あ" `shouldEqual` true
    places dictionary [ "う", "い", "あい" ] `shouldEqual` [ 3, 1 ]

  it "並び順の誤り、重複、駒にない文字、空の一覧を拒む" do
    let tiles = tilesOf [ "あ", "い" ]
    map words (parse tiles "いあ\nあい\n") `shouldEqual` Left (OutOfOrder 2)
    map words (parse tiles "あい\nあい\n") `shouldEqual` Left (OutOfOrder 2)
    map words (parse tiles "あい\nあう\n") `shouldEqual` Left (UnknownLetter 2)
    map words (parse tiles "\n") `shouldEqual` Left Empty

  it "木で探した結果が、端から調べた結果と一致する" do
    let
      letters = [ "あ", "い", "う" ]
      -- 数を3進数とみなして、短い語に直す
      word n = if n <= 0 then "" else word (n / 3) <> joinWith "" (Array.take 1 (Array.drop (n `mod` 3) letters))
    liftEffect $ quickCheck \numbers wanted0 -> do
      let
        list = Array.sort (Array.nub (map (\n -> word (1 + n `mod` 200)) (numbers <> [ 5 ])))
        wanted = word (1 + wanted0 `mod` 200)
      case parse (tilesOf letters) (joinWith "\n" list) of
        Left problem -> false <?> show problem
        Right dictionary ->
          ( contains dictionary wanted == Array.elem wanted list
              && hasPrefix dictionary wanted == Array.any (isJust <<< stripPrefix (Pattern wanted)) list
          ) <?> show { list, wanted }

  it "正しい一覧をそのまま読む" do
    dictionary <- failLeft (parse (tilesOf [ "あ", "い" ]) "あい\nいあ")
    words dictionary `shouldEqual` [ "あい", "いあ" ]
