-- | 常用漢字表にない漢字か、表にない読み方を含む語に、よみを付ける。一部の字だけでなく、語の漢字の全部に付ける。
-- |
-- | よみは、文字列の中に特別な3文字の印で入れる。画面では、印の所がふりがなになる(UI/Meaning.js)。
-- | 読みを決める手順と印の形は Ruby.js にある。
module Core.Ruby
  ( Rubies
  , read
  , textRuby
  , units
  , wordRuby
  ) where

import Data.Function.Uncurried (Fn2, Fn3, runFn2, runFn3)

-- | 常用漢字表と、語の読みの一覧。
foreign import data Rubies :: Type

foreign import readImpl :: Fn2 String String Rubies
foreign import wordImpl :: Fn3 Rubies String String String
foreign import textImpl :: Fn2 Rubies String String

-- | 文を1文字ずつに分ける。よみの付いた所は、途中で分けないよう1つにする。
foreign import units :: String -> Array String

-- | joyo.txt と rubies.txt の中身から表を作る。どちらも空なら、よみは付かない。
read :: String -> String -> Rubies
read = runFn2 readImpl

-- | 書き方と、その語の読みから、よみの付いた書き方を作る。
wordRuby :: Rubies -> String -> String -> String
wordRuby = runFn3 wordImpl

-- | 文の中の語によみを付ける。
textRuby :: Rubies -> String -> String
textRuby = runFn2 textImpl
