-- | 欄に収まらない長い文を、順に見せる画面に分ける。
-- | 収まるかどうかは、呼び出した側が測る。
module UI.Pages
  ( pack
  , paginate
  ) where

import Prelude

import Core.Config (letters)
import Data.Array ((!!))
import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String (Pattern(..), contains, joinWith)

-- | 行の並びを、途中で切らずに、fits を満たす画面に分ける。1つで収まらない行も、そのまま1画面にする。
pack :: forall a m. Monad m => (Array a -> m Boolean) -> Array a -> m (Array (Array a))
pack fits = fill []
  where
  fill page lines = case Array.uncons lines of
    Nothing -> pure (if Array.null page then [] else [ page ])
    Just { head, tail } -> do
      let longer = Array.snoc page head
      together <- if Array.null page then pure true else fits longer
      if together then fill longer tail else Array.cons page <$> fill [ head ] tail

-- | 行の並びを、fits を満たす画面に分ける。どの文字も落とさない。
-- | 行はなるべく途中で切らず、1つで収まらない行だけを、切りのよい所で分ける。
paginate :: forall m. Monad m => (Array String -> m Boolean) -> Array String -> m (Array (Array String))
paginate fits = fill []
  where
  -- page は、詰めている途中の画面
  fill page lines = case Array.uncons lines of
    Nothing -> pure (if Array.null page then [] else [ page ])
    Just { head, tail } -> do
      together <- fits (Array.snoc page head)
      if together then fill (Array.snoc page head) tail
      else if not (Array.null page) then Array.cons page <$> fill [] lines
      else do
        pieces <- split (letters head)
        case Array.unsnoc pieces of
          Nothing -> fill [] tail
          Just { init, last } -> (map Array.singleton init <> _) <$> fill [ last ] tail

  -- 1つの行を分ける。1文字も入らない欄では、分けずにそのまま出す
  split line = do
    whole <- fitting line
    if whole then pure [ joinWith "" line ]
    else do
      most <- longest line 0 (Array.length line)
      if most == 0 then pure [ joinWith "" line ]
      else do
        let at = breakAt line most
        Array.cons (joinWith "" (Array.take at line)) <$> split (Array.drop at line)

  -- 収まる最も長い文字数。low 文字は収まり、high 文字は収まらない
  longest line low high
    | high - low <= 1 = pure low
    | otherwise = do
        let middle = (low + high) / 2
        ok <- fitting (Array.take middle line)
        if ok then longest line middle high else longest line low middle

  fitting line = fits [ joinWith "" line ]

-- | most 文字までで、切りのよい文字数。文の終わり、読点や括弧の後、語の途中でない所の順に探す。
-- | 短い画面が続かないよう、半分より前では切らない。
breakAt :: Array String -> Int -> Int
breakAt line most = fromMaybe most (Array.findMap (\good -> Array.find good candidates) [ after "。！？", after "、，；・）)」』】", clean ])
  where
  candidates = Array.reverse (Array.range (most / 2 + 1) most)
  after marks count = clean count && maybe false (among marks) (line !! (count - 1))
  clean count = case line !! (count - 1), line !! count of
    Just before, Just next -> not (among notFirst next) && not (alphanumeric before && alphanumeric next)
    _, _ -> true
  among marks letter = contains (Pattern letter) marks
  alphanumeric letter = between "0" "9" letter || between "A" "Z" letter || between "a" "z" letter

-- | 行の始めに置かない文字。
notFirst :: String
notFirst = "、。，．・：；！？）」』】〕〉》ー々ぁぃぅぇぉっゃゅょゎァィゥェォッャュョヮ,.:;!?)% "
