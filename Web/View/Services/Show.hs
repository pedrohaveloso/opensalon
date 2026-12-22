module Web.View.Services.Show where

import Application.Account (isTeamSignedIn)
import Application.Booking.Rules
import Web.View.Component.Catalog
import Web.View.Prelude

data ShowView = ShowView
  { service :: Service,
    images :: [ServiceImage],
    professionalNames :: [Text]
  }

instance View ShowView where
  beforeRender ShowView {service} = setTitle service.name

  html ShowView {service, images, professionalNames} =
    [hsx|
      {backLink (pathTo ServicesAction) "Todos os serviços"}

      <article class={articleClass}>
        {unless (null images) gallery}

        <div>
          <h1 class="text-4xl">{service.name}</h1>
          <p class="mt-3 font-display text-3xl font-bold text-brand">{formatPrice service.priceInCents}</p>

          <div class="mt-4 flex flex-wrap items-center gap-x-4 gap-y-2">
            <span>Duração: {formatDuration service.durationInMinutes}</span>
            {renderAvailability service}
          </div>

          <p class="mt-6 max-w-prose whitespace-pre-line">{service.description}</p>
          {unless (null professionalNames) professionals}

          {unless isTeamSignedIn booking}
        </div>
      </article>
    |]
    where
      articleClass :: Text
      articleClass = if null images then "max-w-2xl" else "grid gap-8 md:grid-cols-2 md:gap-12"

      gallery = [hsx|<div class="grid content-start gap-3">{forEach images renderImage}</div>|]

      renderImage image =
        [hsx|<img src={image.imageUrl} alt={"Foto do serviço " <> service.name} class="aspect-4/3 w-full rounded-box object-cover"/>|]

      professionals = [hsx|<p class="mt-4"><strong>Profissional:</strong> {intercalate ", " professionalNames}</p>|]

      booking = [hsx|<div class="mt-8">{bookingButton}</div>|]

      bookingButton
        | isBookable service = [hsx|<a href={bookingPathFor service} class="btn btn-primary btn-lg">Agendar esse serviço</a>|]
        | otherwise = [hsx|<button type="button" class="btn btn-lg" disabled="disabled">Agendamento indisponível</button>|]
