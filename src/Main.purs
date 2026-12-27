-- | 始まり。設定を読み込み、画面を出す。index.html から呼ばれる。
module Main (main) where

import Prelude

import App.Load (load)
import Core.Bundled (messages)
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Halogen as H
import Halogen.Aff as HA
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Halogen.VDom.Driver (runUI)
import UI.App as App

main :: Effect Unit
main = HA.runHalogenAff do
  body <- HA.awaitBody
  load >>= case _ of
    Left problems -> void (runUI (failure problems) unit body)
    Right loaded -> void (runUI App.component loaded body)

-- | 設定を読めないときは、ゲームを始めずに理由を出す。
-- | text.json も読めていないかもしれないので、見出しはビルドで中に入れたものを使う。
failure :: forall query input output m. Array String -> H.Component query input output m
failure problems = H.mkComponent
  { initialState: const unit
  , render: \_ -> HH.div [ HP.id "failure", HP.attr (HH.AttrName "role") "alert" ]
      [ HH.h1_ [ HH.text messages.heading ]
      , HH.ul_ (map (\problem -> HH.li_ [ HH.text problem ]) problems)
      ]
  , eval: H.mkEval H.defaultEval { initialize = Nothing :: Maybe Unit }
  }
