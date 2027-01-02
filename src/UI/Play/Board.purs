-- | 盤面のマスと駒の描画。
-- |
-- | 時計が進むたび、指が動くたびに画面全体を作り直すと、大きな盤面では重い。マスと駒は、見え方を
-- | 決める値が変わったときだけ作り直す(memoized)。盤面の中身は、変わると必ず新しい値になるので、
-- | 1マスずつ比べずに、同じ値かどうか(unsafeRefEq)だけを見る。
module UI.Play.Board
  ( Tiles
  , cellLayer
  , face
  , position
  , tileLayer
  ) where

import Prelude

import App.Load (designFace, variables)
import Core.Board (Area, Board, Mark, Placed, Pos, Warp(..), cellsIn, placedIn, turnArea, warpName, wrap)
import Core.Config (mixedDesign)
import Data.Array as Array
import Data.Set (Set)
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Elements.Keyed as HK
import Halogen.HTML.Properties as HP
import UI.Panel (attr, classes, given)
import Unsafe.Reference (unsafeRefEq)

-- | 駒の見え方を決める、すべての値。
type Tiles =
  { board :: Board
  -- | 描く範囲
  , near :: Area
  -- | 選んでいるマス
  , chosen :: Array Pos
  -- | ヒントで光らせるマス
  , hinted :: Array Pos
  -- | 今、単語になった駒の番号。keep なら膨らませて見せ、そうでなければ消していく
  , cleared :: Array Int
  -- | これまでに単語になって、残っている駒の番号
  , joined :: Set Int
  , keep :: Boolean
  -- | これより小さい番号の駒は、上から落ちてこない
  , settledId :: Int
  -- | 駒の柄の数と、取り混ぜるときに1回りごとにずらす数
  , designs :: Int
  , designShift :: Int
  }

-- | 盤面のマス。欠けた所は描かない。
cellLayer :: forall action slots m. { board :: Board, near :: Area, marks :: Array Mark } -> H.ComponentHTML action slots m
cellLayer = HH.memoized same draw
  where
  -- 駒が動いても、マスは変わらない
  same a b = a.near == b.near && a.board.size == b.board.size && unsafeRefEq a.board.missing b.board.missing && unsafeRefEq a.marks b.marks

  -- マスの場所を鍵にして、動かしたときに入ってきたマスだけを作る
  draw { board, near, marks } = HK.div [ HP.id "cells" ] $ (marks >>= frame board near) <>
    ( cellsIn near board <#> \pos ->
        Tuple (show pos.column <> "," <> show pos.row)
          (HH.div [ classes [ "cell" ], HP.style (position pos) ] (map sign (Array.filter (\mark -> mark.pos == pos) marks)))
    )

  -- 仕掛けの矢印。形は style.css で描く。回すマスには、回る範囲の大きさを書く
  sign { warp } = HH.i [ classes [ "warp", "warp-" <> warpName warp ] ] (map (\side -> HH.text (show side)) (Array.fromFoldable (sideOf warp)))

  -- 回る範囲を囲む点線。範囲の端のマスに辺を1つずつ描くので、盤面の端を越える分は反対の端に出る
  frame board near { pos, warp } = case sideOf warp of
    Nothing -> []
    Just side -> do
      let area = turnArea side pos
      x <- Array.range 0 (side - 1)
      y <- Array.range 0 (side - 1)
      let
        at = wrap board.size { column: area.left + x, row: area.bottom + y }
        edges = Array.mapMaybe (\(Tuple name on) -> if on then Just ("edge-" <> name) else Nothing)
          [ Tuple "left" (x == 0), Tuple "right" (x == side - 1), Tuple "bottom" (y == 0), Tuple "top" (y == side - 1) ]
        seen = at.column >= near.left && at.column <= near.right && at.row >= near.bottom && at.row <= near.top
      if Array.null edges || not seen then []
      else
        [ Tuple ("area-" <> show pos.column <> "," <> show pos.row <> "-" <> show x <> "," <> show y)
            (HH.div [ classes ([ "turn-edge" ] <> edges), HP.style (position at) ] [])
        ]

  sideOf = case _ of
    TurnRight side -> Just side
    TurnLeft side -> Just side
    _ -> Nothing

-- | 盤面の駒。
tileLayer :: forall action slots m. Tiles -> H.ComponentHTML action slots m
tileLayer = HH.memoized same draw
  where
  same a b = unsafeRefEq a.board b.board && unsafeRefEq a.joined b.joined && a { board = unit, joined = unit } == b { board = unit, joined = unit }

  -- 番号を鍵にして同じ駒の要素を使い回すと、場所が変わったときに CSS で滑らかに動く
  draw tiles@{ board, near } = HK.div [ HP.id "tiles" ] (map (tile tiles) (Array.sortWith _.tile.id (placedIn near board)))

  tile :: Tiles -> Placed -> Tuple String (H.ComponentHTML action slots m)
  tile { chosen, hinted, cleared, joined, keep, settledId, designs, designShift } { tile: { id, letter }, pos } = Tuple (show id) $
    HH.div
      [ classes
          ( [ "tile" ]
              <> given (Array.elem pos chosen) "selected"
              <> given (Set.member id joined || justMade) "joined"
              <> given justMade (if keep then "joining" else "vanishing")
              <> given (Array.elem pos hinted) "hinted"
              <> given (id < settledId) "settled"
          )
      , HP.style (position pos <> ";" <> face { designs, designShift } id)
      , attr "data-column" (show pos.column)
      , attr "data-row" (show pos.row)
      ]
      [ HH.span_ [ HH.text letter ] ]
    where
    justMade = Array.elem id cleared

-- | マスの場所。画面上の位置への計算は style.css でする。
position :: Pos -> String
position pos = variables [ Tuple "column" (show pos.column), Tuple "row" (show pos.row) ]

-- | 柄を取り混ぜるときに、番号 id の駒の面を塗る指定。どの柄にするかは Core/Config.purs で決める。
face :: { designs :: Int, designShift :: Int } -> Int -> String
face mix id = variables [ Tuple "own-face" (designFace (mixedDesign mix id)) ]
