module Web.View.Component.Catalog where

import Application.Booking.Rules
import Application.Catalog
import Web.View.Prelude

renderPriceList :: [CatalogService] -> Html
renderPriceList services =
  [hsx|
    <ul class="grid gap-x-12 lg:grid-cols-2">
      {forEach services renderPriceListItem}
    </ul>
  |]

renderPriceListItem :: CatalogService -> Html
renderPriceListItem CatalogService {service, images} =
  [hsx|
    <li class="border-b border-base-300">
      <a href={ShowServiceAction service.id} class="group flex gap-4 py-5">
        {renderThumbnail (head images)}

        <div class="min-w-0 flex-1">
          <div class="price-row">
            <h3 class="text-lg group-hover:text-brand">{service.name}</h3>
            <span class="price-row-leader"></span>
            <span class="font-display text-lg font-bold tabular-nums">{formatPrice service.priceInCents}</span>
          </div>

          <p class="muted mt-1 line-clamp-2">{service.description}</p>

          <div class="mt-2 flex flex-wrap items-center gap-x-4 gap-y-1 text-sm">
            <span>Duração: {formatDuration service.durationInMinutes}</span>
            {renderAvailability service}
          </div>
        </div>
      </a>
    </li>
  |]

renderThumbnail :: Maybe ServiceImage -> Html
renderThumbnail = \case
  Just image -> [hsx|<img src={image.imageUrl} alt="" loading="lazy" class="size-20 shrink-0 rounded-box object-cover"/>|]
  Nothing -> [hsx|<span class="grid size-20 shrink-0 place-items-center rounded-box bg-secondary text-brand">{icon "scissors" "size-7"}</span>|]

renderAvailability :: Service -> Html
renderAvailability service
  | service.status == Unavailable = [hsx|<span class="tag bg-base-300">Indisponível no momento</span>|]
  | isSoldOut service = [hsx|<span class="tag bg-base-300">Esgotado</span>|]
  | otherwise = forEach service.quantity renderRemaining
  where
    renderRemaining :: Int -> Html
    renderRemaining 1 = [hsx|<span class="tag bg-warning text-warning-content">Última vaga</span>|]
    renderRemaining quantity = [hsx|<span class="tag bg-warning text-warning-content">Restam {quantity} vagas</span>|]

bookingPathFor :: Service -> Text
bookingPathFor service = pathTo NewAppointmentAction <> "?serviceIds=" <> tshow service.id
