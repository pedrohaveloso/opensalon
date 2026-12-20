module Web.View.Home.Index where

import Application.Catalog
import Web.View.Component.Catalog
import Web.View.Layout (phoneLink)
import Web.View.Prelude

data IndexView = IndexView
  { settings :: SalonSetting,
    slides :: [CarouselSlide],
    services :: [CatalogService],
    businessHours :: [BusinessHour]
  }

instance View IndexView where
  html IndexView {settings, slides, services, businessHours} =
    [hsx|
      <section class={heroClass}>
        <div class="flex flex-col justify-center py-4">
          <h1 class="text-4xl leading-tight sm:text-5xl">{settings.headline}</h1>
          <p class="muted mt-4 max-w-prose text-lg">{settings.description}</p>
        </div>

        {unless (null slides) (renderCarousel slides)}
      </section>

      <section class="mt-16" aria-labelledby="services-title">
        <h2 id="services-title" class="mb-4 text-3xl">Serviços e preços</h2>
        {renderServices services}
      </section>

      {when hasSalonInformation salonInformation}
    |]
    where
      heroClass :: Text
      heroClass = if null slides then "max-w-3xl" else "grid gap-8 md:grid-cols-2 lg:gap-12"

      hasContact = settings.address /= "" || settings.phone /= ""
      hasSalonInformation = not (null businessHours) || hasContact

      salonInformation =
        [hsx|
          <section class="mt-16 grid gap-10 rounded-box bg-secondary p-6 text-secondary-content sm:p-10 md:grid-cols-2">
            {unless (null businessHours) (renderBusinessHours businessHours)}
            {when hasContact (renderContact settings)}
          </section>
        |]

renderCarousel :: [CarouselSlide] -> Html
renderCarousel slides =
  [hsx|
    <div class="relative">
      <div data-carousel-track="true" class="carousel aspect-4/3 w-full rounded-box" tabindex="0" role="group" aria-label="Fotos do salão">
        {forEach slides renderSlide}
      </div>

      {when (length slides > 1) carouselButtons}
    </div>
  |]
  where
    renderSlide slide =
      [hsx|
        <div class="carousel-item h-full w-full">
          <img src={slide.imageUrl} alt={slide.description} class="h-full w-full object-cover"/>
        </div>
      |]

    carouselButtons =
      [hsx|
        <div class="absolute right-4 bottom-4 flex gap-2">
          <button type="button" data-carousel-step="-1" class="btn btn-square bg-base-100" aria-label="Foto anterior">
            {icon "chevron-left" "size-5"}
          </button>
          <button type="button" data-carousel-step="1" class="btn btn-square bg-base-100" aria-label="Próxima foto">
            {icon "chevron-right" "size-5"}
          </button>
        </div>
      |]

renderServices :: [CatalogService] -> Html
renderServices [] = [hsx|<p class="muted">Os serviços do salão vão aparecer aqui em breve.</p>|]
renderServices services = renderPriceList services

renderBusinessHours :: [BusinessHour] -> Html
renderBusinessHours businessHours =
  [hsx|
    <div>
      <h2 class="mb-4 text-2xl">Quando abrimos</h2>
      <dl class="grid gap-2">{forEach [1 .. 7] renderWeekday}</dl>
    </div>
  |]
  where
    renderWeekday :: Int -> Html
    renderWeekday weekday =
      [hsx|
        <div class="flex justify-between gap-4">
          <dt>{capitalize (weekdayName (toEnum weekday))}</dt>
          <dd class="font-semibold tabular-nums">{hoursOn weekday}</dd>
        </div>
      |]

    hoursOn :: Int -> Text
    hoursOn weekday =
      businessHours
        |> find (\businessHour -> businessHour.weekday == weekday)
        |> maybe "Fechado" (\businessHour -> formatTimeOfDay businessHour.opensAt <> " às " <> formatTimeOfDay businessHour.closesAt)

renderContact :: SalonSetting -> Html
renderContact settings =
  [hsx|
    <div>
      <h2 class="mb-4 text-2xl">Onde estamos</h2>
      {when (settings.address /= "") address}
      {when (settings.phone /= "") phone}
    </div>
  |]
  where
    address = [hsx|<p class="mb-3">{settings.address}</p>|]
    phone = [hsx|<p>Telefone: {phoneLink settings.phone}</p>|]
