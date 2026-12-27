-- | なぞる操作。8方向に隣り合う駒をつないで単語を作る。
-- | 消えた駒の上の駒が落ち、補充があれば上から新しい駒が入る。
module Core.Mode.Trace
  ( hint
  , play
  , start
  , words
  ) where

import Prelude

import Core.Board (Supply)
import Core.State (Event(..), Rejection(..), Setup, State, collapse, deal, isEasy, isNew, judge, lengths)
import Core.Words (Path, makeable, paths, validate)
import Data.Array as Array
import Data.Bifunctor (lmap)
import Data.Either (Either)
import Data.Foldable (oneOf)
import Data.Maybe (Maybe)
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
  let ids = map _.id tiles
  pure [ Cleared { made: [ made ], ids }, Settled (collapse setup made ids state) ]

-- | まだ使っておらず、今の盤面で作れる単語。空になったら終わり。
words :: Setup -> State -> Set String
words setup state = makeable (lengths setup) setup.dictionary (isNew setup state) state.board

-- | 作れる単語の、最初の数文字の場所。答えをすべて見せないよう、数は rules.json の hintLetters で決める。
-- | やさしい語を先に選ぶ。
hint :: Setup -> State -> Maybe Path
hint setup state =
  Array.take setup.rules.modes.trace.hintLetters <$> oneOf [ find (isEasy setup state), find (isNew setup state) ]
  where
  find accept = Array.head (paths (lengths setup) setup.dictionary accept state.board)
