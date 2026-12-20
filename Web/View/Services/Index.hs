module Web.View.Services.Index where

import Application.Catalog
import Web.View.Component.Catalog
import Web.View.Prelude

newtype IndexView = IndexView {services :: [CatalogService]}

instance View IndexView where
  beforeRender _ = setTitle "Serviços"

  html IndexView {services} =
    [hsx|
      {pageHeader "Serviços e preços" mempty}
      {if null services then noServices else renderPriceList services}
    |]
    where
      noServices = emptyState "Nenhum serviço por enquanto" mempty
