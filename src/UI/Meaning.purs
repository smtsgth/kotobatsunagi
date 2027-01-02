-- | 単語の意味の1行を描き、欄に収まるかを測る。描き方と測り方は Meaning.js にある。
-- | よみの印(Core.Ruby)の付いた所には、漢字の上に小さくよみを出す。
module UI.Meaning
  ( briefLine
  , fits
  , fitsBrief
  , fullLine
  ) where

import Prelude

import Core.Config (Ui)
import Effect (Effect)
import Halogen.HTML as HH
import UI.Panel (attr)
import UI.Text (Line, lineText)
import Web.DOM.Element (Element)

foreign import fitsBriefImpl :: { rows :: Int, least :: Int } -> Element -> Array Line -> Effect Boolean

-- | 意味の欄に、くわしい意味の行の並びがスクロールなしで収まるか。
foreign import fits :: Element -> Array String -> Effect Boolean

-- | 意味の欄に、簡素な意味の行の並びがスクロールなしで収まるか。
fitsBrief :: Ui -> Element -> Array Line -> Effect Boolean
fitsBrief { briefRows, briefLeastPx } = fitsBriefImpl { rows: briefRows, least: briefLeastPx }

-- | くわしい意味の1つ。
fullLine :: forall slots action. Line -> HH.HTML slots action
fullLine line = HH.element (HH.ElemName "ruby-text") [ attr "text" (lineText line) ] []

-- | 簡素な意味の1つ。画面の幅に合わせて1行か2行に収める。
briefLine :: forall slots action. Ui -> Line -> HH.HTML slots action
briefLine { briefRows, briefLeastPx } { head, body, tail } = HH.element (HH.ElemName "brief-line")
  [ attr "head" head, attr "body" body, attr "tail" tail, attr "rows" (show briefRows), attr "least" (show briefLeastPx) ]
  []
