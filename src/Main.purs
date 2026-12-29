-- | 始まり。設定を読み込み、画面を出す。index.html から呼ばれる。
module Main (main) where

import Prelude

import App.Load (load)
import App.Storage as Storage
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Class (liftEffect)
import Halogen as H
import Halogen.Aff as HA
import Halogen.VDom.Driver (runUI)
import UI.App as App
import UI.Browser (renew)
import UI.Panel as Panel

-- | 設定を読み終えたら、保存してある値と一緒に全体の画面(UI.App)に渡す。
main :: Effect Unit
main = HA.runHalogenAff do
  body <- HA.awaitBody
  load >>= case _ of
    Left problems -> do
      renewing <- liftEffect renew
      unless renewing (void (runUI (failure problems) unit body))
    Right loaded -> do
      kept <- liftEffect Storage.loadAll
      void (runUI App.component { loaded, kept } body)

-- | 設定を読めないときは、ゲームを始めずに理由を出す。
failure :: forall query input output m. Array String -> H.Component query input output m
failure problems = H.mkComponent
  { initialState: const unit
  , render: \_ -> Panel.failure problems
  , eval: H.mkEval H.defaultEval { initialize = Nothing :: Maybe Unit }
  }
