-- | CPU どうしを何度も戦わせ、性格ごとの勝ち数、得点、考える速さを測る。
-- | 性格の値や規則を変えたときに、強さの順が崩れていないか、必ず終わるかを確かめるのに使う。
-- |
-- | 使い方: npm run versus -- <trace|swap|place> <回数> <補充の数> <性格> <性格> [性格] [性格]
-- | 性格は versus.json の presets の id。始める順は回ごとにずらす
module Tools.Versus (main) where

import Prelude

import Core.Config (Amount(..))
import Core.Cpu (Mind, begin, mindOf, think)
import Core.Game as Game
import Core.Match (Finish, Turn(..), advance, pass, start, winners)
import Core.Versus (Kind(..))
import Data.Array ((!!))
import Data.Array as Array
import Data.DateTime.Instant (unInstant)
import Data.Either (Either(..))
import Data.Foldable (for_, sum)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (joinWith)
import Data.Time.Duration (Milliseconds(..))
import Data.Traversable (for)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Effect.Exception (throw)
import Effect.Now (now)
import Foreign.Object as Object
import Node.Process (argv)
import Tools.Files (readConfig, readControl, readDictionary, readEasy, readSettings)

-- | 1回の対戦の結果。scores と won は、渡した性格の順。
type Result = { finish :: Finish, scores :: Array Int, won :: Array Boolean, turns :: Int }

-- | 引数のとおりに戦わせ、1回ごとの結果と、性格ごとのまとめを書き出す。
main :: Effect Unit
main = do
  args <- Array.drop 2 <$> argv
  control <- readControl args
  defaults <- _.versus <$> readSettings
  config <- readConfig
  dictionary <- readDictionary config
  easy <- readEasy config
  let
    count = fromMaybe defaults.count (args !! 1 >>= Int.fromString)
    refill = fromMaybe defaults.refill (args !! 2 >>= Int.fromString)
    presets = Array.drop 3 args
    size = Array.length presets
    setup =
      { rules: config.rules
      , settings: config.rules.defaults { control = control, refill = Limited refill }
      , tiles: config.tiles
      , dictionary
      , easy
      }
    seatOf preset = { kind: Cpu, name: preset, preset, changed: Object.empty }

    match :: Int -> Result
    match round = go 0 begun
      where
      -- 先に打つほうが有利かもしれないので、1つずつずらす
      shift = round `mod` size
      seats = map seatOf (Array.drop shift presets <> Array.take shift presets)
      begun = start config.versus (config.versus.defaults { seats = seats }) setup round
      minds = map (\player -> mindOf setup player.seed <$> player.cpu) begun.match.players

      go :: Int -> _ -> Result
      go turns at = case turn (join (minds !! at.match.turn)) at of
        Next next -> go (turns + 1) next
        Finished finish { match: ended } ->
          let
            unshift :: forall a. Array a -> Array a
            unshift list = Array.drop (size - shift) list <> Array.take (size - shift) list
            best = map _.seed (winners ended)
          in
            { finish, turns, scores: unshift (map _.score ended.players), won: unshift (map (\player -> Array.elem player.seed best) ended.players) }

    turn :: Maybe Mind -> _ -> Turn
    turn mind at = case mind of
      Nothing -> pass at
      Just one ->
        let
          Tuple move gen = think (begin config.versus.limits one at.game.state at.match)
          moved = at { match = at.match { gen = gen } }
        in
          case move <#> \chosen -> Game.play chosen at.game of
            Just (Right events) -> advance moved { game = Game.final events at.game }
            _ -> pass moved
  when (size < 2) (throw "性格を2つ以上書いてください")
  for_ presets \id -> when (not (Array.any (\preset -> preset.id == id) config.versus.presets)) (throw (id <> " という性格はありません"))
  Milliseconds before <- unInstant <$> now
  results <- for (Array.range 1 count) \round -> do
    let result = match round
    log (show round <> ": " <> joinWith " / " (map show result.scores) <> " " <> show result.finish)
    pure result
  Milliseconds after <- unInstant <$> now
  forWithIndex_ presets \index id -> do
    let mean = sum (Array.mapMaybe (\result -> result.scores !! index) results) / count
    log (id <> " 勝ち " <> show (Array.length (Array.filter (\result -> result.won !! index == Just true) results)) <> "/" <> show count <> "、平均 " <> show mean <> "点")
  let
    turns = sum (map _.turns results)
    elapsed = Int.round (after - before)
  log ("1回の手数 " <> show (turns / count) <> "、1手の計算 " <> show (elapsed / max 1 turns) <> "ミリ秒")
