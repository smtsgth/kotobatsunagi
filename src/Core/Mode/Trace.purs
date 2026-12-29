-- | なぞる操作。8方向に隣り合う駒をつないで単語を作る。
-- | 消えた駒の上の駒が落ち、補充があれば上から新しい駒が入る。
module Core.Mode.Trace
  ( hint
  , play
  , start
  , words
  ) where

import Prelude

import Core.Board (Supply, refill)
import Core.State (Event(..), Hint, Rejection(..), Setup, State, collapse, deal, isNew, judge, lengths, preferEasy)
import Core.Words (Path, firstPath, makeable, validate)
import Data.Array as Array
import Data.Bifunctor (lmap)
import Data.Either (Either)
import Data.Maybe (Maybe(..))
import Data.Set (Set)
import Data.String (joinWith)

-- | 盤面を駒で埋めて始める。
start :: Setup -> Supply -> State
start = deal

-- | 経路を検査し、単語なら消す。
play :: Setup -> State -> Path -> Either Rejection (Array Event)
play setup state path = do
  tiles <- lmap InvalidPath (validate (lengths setup) state.board path)
  made <- judge setup state (joinWith "" (map _.letter tiles))
  let cleared = { made: [ made ], ids: map _.id tiles }
  pure [ Cleared cleared, Settled (collapse (refill setup.tiles.tiles) setup cleared path state) ]

-- | まだ使っておらず、今の盤面で作れる単語。空になったら終わり。countLimit を超えたら、そこで数えるのをやめる。
words :: Setup -> State -> Set String
words setup state = makeable setup.rules.countLimit (lengths setup) setup.dictionary (isNew setup state) state.board

-- | 作れる単語の、最初の数文字の場所。答えをすべて見せないよう、数は rules.json の hintLetters で決める。
hint :: Setup -> State -> Maybe Hint
hint setup state = preferEasy setup state (\accept -> firstPath (lengths setup) setup.dictionary accept state.board)
  <#> \path -> { cells: Array.take setup.rules.modes.trace.hintLetters path, tile: Nothing, letter: Nothing }
