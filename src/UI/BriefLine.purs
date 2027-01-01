-- | 「簡素」の意味を、画面の幅に合わせて1行か2行に収める要素。収め方は BriefLine.js にある。
module UI.BriefLine
  ( briefLine
  , fitsBrief
  ) where

import Prelude

import Core.Config (Ui)
import Effect (Effect)
import Halogen.HTML as HH
import UI.Panel (attr)
import UI.Text (Line)
import Web.DOM.Element (Element)

-- | 意味の欄に、行の並びがスクロールなしで収まるか。
foreign import fitsBriefImpl :: { rows :: Int, least :: Int } -> Element -> Array Line -> Effect Boolean

fitsBrief :: Ui -> Element -> Array Line -> Effect Boolean
fitsBrief { briefRows, briefLeastPx } = fitsBriefImpl { rows: briefRows, least: briefLeastPx }

-- | 意味の1つ。
briefLine :: forall slots action. Ui -> Line -> HH.HTML slots action
briefLine { briefRows, briefLeastPx } { head, body, tail } = HH.element (HH.ElemName "brief-line")
  [ attr "head" head, attr "body" body, attr "tail" tail, attr "rows" (show briefRows), attr "least" (show briefLeastPx) ]
  []
