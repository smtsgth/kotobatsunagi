-- | 自動で何度も遊び、必ず終わるか、何手かかるか、何点になるかを測る。
-- | 規則や確率を変えたときに、終わらなくなっていないか、点が偏っていないかを確かめるのに使う。
-- |
-- | 使い方: npm run simulate -- <trace|swap|place> <回数> [最初の種] [形] [大きさ] [補充の数] [plain]
-- | 形は rules.json の shapes の id か rectangle、大きさは choices.board.presets の番号(0から)。
-- | 最後に plain と書くと、小さい「っゃゅょ」の駒を使わない
module Tools.Simulate (main) where

import Prelude

import Core.Board (gaps)
import Core.Config (Amount(..), Control(..), freeLetters, tilesFor)
import Core.Dictionary (withoutSmall)
import Core.Game (Game, Move)
import Core.Game as Game
import Core.Mode.Swap as Swap
import Core.Random (Gen, below, fromSeed)
import Core.State (isNew, lengths)
import Core.Words (paths)
import Data.Array ((!!))
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (maximum, minimum, sum)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Node.Process (argv)
import Tools.Files (readConfig, readControl, readDictionary, readSettings)

-- | 1回のプレイの結果。ended は、手がなくなって終わったか。
type Result = { moves :: Int, words :: Int, score :: Int, ended :: Boolean }

-- | 引数のとおりに遊び、手数、単語、得点の平均と範囲を書き出す。
main :: Effect Unit
main = do
  args <- Array.drop 2 <$> argv
  control <- readControl args
  { simulate } <- readSettings
  let
    count = fromMaybe simulate.count (args !! 1 >>= Int.fromString)
    first = fromMaybe simulate.firstSeed (args !! 2 >>= Int.fromString)
    shape = args !! 3
    size = args !! 4 >>= Int.fromString
    refill = args !! 5 >>= Int.fromString
  config <- readConfig
  dictionary <- readDictionary config
  let
    small = args !! 6 /= Just "plain"
    settings = config.rules.defaults
      { control = control
      , small = small
      , shape = if shape == Just "rectangle" then Nothing else shape
      , board = fromMaybe config.rules.defaults.board (size >>= (config.rules.choices.board.presets !! _))
      , refill = maybe config.rules.defaults.refill Limited refill
      }
    setup =
      { rules: config.rules
      , settings
      , tiles: tilesFor settings config.tiles
      , dictionary: if small then dictionary else withoutSmall config.tiles dictionary
      , easy: Set.empty
      }
    results = map (\seed -> run simulate.moveLimit (Game.start setup seed) (fromSeed (seed + 1))) (Array.range first (first + count - 1))
  log ("終わった回数 " <> show (Array.length (Array.filter _.ended results)) <> "/" <> show count)
  report "手数" (map _.moves results)
  report "単語" (map _.words results)
  report "得点" (map _.score results)
  where
  report name values = log
    ( name <> " 平均 " <> show (sum values / max 1 (Array.length values))
        <> "、最小 "
        <> show (fromMaybe 0 (minimum values))
        <> "、最大 "
        <> show (fromMaybe 0 (maximum values))
    )

-- | 終わらない場合に備え、手数に限りを付ける。
run :: Int -> Game -> Gen -> Result
run moveLimit = go 0
  where
  go :: Int -> Game -> Gen -> Result
  go moves game gen
    | Game.movesLeft game == 0 = result moves game true
    | moves >= moveLimit = result moves game false
    | otherwise =
        let
          Tuple move next = choose game gen
        in
          case move of
            Nothing -> result moves game false
            Just chosen -> case Game.play chosen game of
              Left _ -> result moves game false
              Right events -> go (moves + 1) (Game.final events game) next

  result moves { state } ended = { moves, words: Array.length state.made, score: state.score, ended }

-- | できる手を1つ、無作為に選ぶ。
choose :: Game -> Gen -> Tuple (Maybe Move) Gen
choose { setup, state } gen = case setup.settings.control of
  Trace -> pick (map Game.Trace (paths (lengths setup) setup.dictionary (isNew setup state) state.board)) gen
  Swap -> pick (map (\(Tuple a b) -> Game.Swap a b) (Swap.swaps setup state)) gen
  Place | freeLetters setup.settings -> pick (Game.Write <$> map _.letter setup.tiles.tiles <*> gaps state.board) gen
  Place -> pick (Game.Place <$> map _.id state.hand <*> gaps state.board) gen
  where
  pick :: Array Move -> Gen -> Tuple (Maybe Move) Gen
  pick moves source =
    let
      Tuple index next = below (Array.length moves) source
    in
      Tuple (moves !! index) next
