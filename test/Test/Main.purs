module Test.Main (main) where

import Prelude

import Effect (Effect)
import Test.App.PrefsSpec as PrefsSpec
import Test.App.StorageSpec as StorageSpec
import Test.Core.BoardSpec as BoardSpec
import Test.Core.BriefSpec as BriefSpec
import Test.Core.BundledSpec as BundledSpec
import Test.Core.ConfigSpec as ConfigSpec
import Test.Core.DictionarySpec as DictionarySpec
import Test.Core.DisplaySpec as DisplaySpec
import Test.Core.GameSpec as GameSpec
import Test.Core.MeaningsSpec as MeaningsSpec
import Test.Core.RecordsSpec as RecordsSpec
import Test.Core.RubySpec as RubySpec
import Test.Core.SoundSpec as SoundSpec
import Test.Core.VersusSpec as VersusSpec
import Test.Core.WordsSpec as WordsSpec
import Test.Spec.Reporter.Console (consoleReporter)
import Test.Spec.Runner.Node (runSpecAndExitProcess)
import Test.Tools.ReadingsSpec as ReadingsSpec
import Test.UI.GestureSpec as GestureSpec
import Test.UI.PagesSpec as PagesSpec

-- | すべてのテストを順に走らせ、1つでも失敗すれば誤りとして終わる。
main :: Effect Unit
main = runSpecAndExitProcess [ consoleReporter ] do
  BundledSpec.spec
  ConfigSpec.spec
  SoundSpec.spec
  BoardSpec.spec
  DictionarySpec.spec
  ReadingsSpec.spec
  BriefSpec.spec
  MeaningsSpec.spec
  WordsSpec.spec
  GameSpec.spec
  VersusSpec.spec
  RecordsSpec.spec
  RubySpec.spec
  PrefsSpec.spec
  DisplaySpec.spec
  StorageSpec.spec
  GestureSpec.spec
  PagesSpec.spec
