module Web.View.Admin.Services.Index where

import Application.Booking.Rules (isSoldOut)
import Application.Catalog
import Web.View.Component.Catalog (renderThumbnail)
import Web.View.Prelude

newtype IndexView = IndexView {services :: [CatalogService]}

instance View IndexView where
  beforeRender _ = setTitle "Serviços"

  html IndexView {services} =
    [hsx|
      {pageHeader "Serviços" newServiceLink}
      {if null services then noServices else serviceList}
    |]
    where
      newServiceLink = [hsx|<a href={AdminNewServiceAction} class="btn btn-primary">Novo serviço</a>|]
      noServices = emptyState "Nenhum serviço cadastrado" newServiceLink

      serviceList =
        [hsx|
          <ul class="divide-y divide-base-300 rounded-box border border-base-300 bg-base-100">
            {forEach services renderService}
          </ul>
        |]

renderService :: CatalogService -> Html
renderService CatalogService {service, images} =
  [hsx|
    <li>
      <a href={AdminEditServiceAction service.id} class="flex flex-wrap items-center gap-x-6 gap-y-3 p-4 hover:bg-base-200">
        {renderThumbnail (head images)}

        <div class="min-w-36 flex-1">
          <p class="font-semibold">{service.name}</p>
          <p class="muted text-sm">{formatDuration service.durationInMinutes}</p>
        </div>

        <span class="font-semibold tabular-nums">{formatPrice service.priceInCents}</span>
        <span class="w-32">{quantityLabel service}</span>
        {serviceStatusTag service.status}
      </a>
    </li>
  |]

quantityLabel :: Service -> Text
quantityLabel service
  | isSoldOut service = "Esgotado"
  | otherwise = case service.quantity of
      Just quantity -> "Quantidade: " <> tshow quantity
      Nothing -> "Sem limite"

serviceStatusTag :: ServiceStatus -> Html
serviceStatusTag status = [hsx|<span class={"tag " <> tagColor}>{catalogStatusLabel status}</span>|]
  where
    tagColor :: Text
    tagColor = case status of
      Active -> "bg-success text-success-content"
      Unavailable -> "bg-warning text-warning-content"
      Inactive -> "bg-base-300"

catalogStatusLabel :: ServiceStatus -> Text
catalogStatusLabel = \case
  Active -> "Ativo"
  Inactive -> "Inativo"
  Unavailable -> "Indisponível"
