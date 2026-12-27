module Test.Core.BundledSpec (spec) where

import Prelude

import Core.Bundled (Messages, constants, messages)
import Core.Config.Decode (ConfigError(..), Problem(..), describeError, parseFile, strings)
import Core.Random (below, fromSeed)
import Data.Array as Array
import Data.Either (Either)
import Data.Tuple (Tuple(..))
import Effect.Class (liftEffect)
import Node.Encoding (Encoding(..))
import Node.FS.Sync (readTextFile)
import Test.Fixture (failLeft)
import Test.Spec (Spec, describe, it)
import Test.Spec.Assertions (shouldEqual)

spec :: Spec Unit
spec = describe "Core.Bundled" do
  it "失敗を伝える文が、型に書いたとおりにすべてある" do
    source <- liftEffect (readTextFile UTF8 "src/messages.json")
    found <- failLeft (parseFile "messages.json" strings source :: Either ConfigError Messages)
    found `shouldEqual` messages

  it "誤りを、ファイル名、項目名、理由の順に書く" do
    let describing field problem = describeError (ConfigError { file: "a.json", field } problem)
    describing "" (InvalidJson "x") `shouldEqual` "a.json: JSON として読めません(x)"
    describing "b.c" Absent `shouldEqual` "a.json の b.c: 項目がありません"
    describing "b" (WrongType "整数") `shouldEqual` "a.json の b: 整数を書いてください"

  it "乱数の列は、最初の版から変わらない" do
    let
      draw 0 _ = []
      draw n gen = case below 1000 gen of Tuple value next -> Array.cons value (draw (n - 1) next)
    constants.random.shifts `shouldEqual` { first: 13, second: 17, third: 5 }
    draw 5 (fromSeed 1) `shouldEqual` [ 92, 897, 550, 100, 127 ]
