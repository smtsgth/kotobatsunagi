-- | 単語の意味の、簡素な説明。
-- |
-- | 別の文は持たず、今の説明から、決まった手順でその場で作る。後から足した意味にも、そのまま付く。
-- | 手順は Brief.js にある。
module Core.Brief
  ( brief
  ) where

import Data.Function.Uncurried (Fn2, runFn2)

foreign import briefImpl :: Fn2 String String String

-- | 読みと意味から、短くした意味を作る。短くできなければ、元のまま返す。
brief :: String -> String -> String
brief = runFn2 briefImpl
