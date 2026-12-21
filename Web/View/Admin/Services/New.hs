module Web.View.Admin.Services.New where

import Web.View.Component.ServiceForm
import Web.View.Prelude

newtype NewView = NewView {service :: Service}

instance View NewView where
  beforeRender _ = setTitle "Novo serviço"

  html NewView {service} =
    [hsx|
      {backLink (pathTo AdminServicesAction) "Serviços"}
      {pageHeader "Novo serviço" mempty}
      {renderServiceForm (pathTo AdminCreateServiceAction) "Criar serviço" service}
    |]
