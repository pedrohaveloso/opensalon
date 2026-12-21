module Web.View.Component.BookingForm where

import Application.Booking.Details
import Application.Booking.Scheduling
import Web.Form.BookingForm
import Web.Form.CustomerPicker
import Web.View.Prelude

renderBookingForm :: Text -> Maybe Text -> BookingForm -> Html
renderBookingForm submitLabel formError form =
  [hsx|
    {errorAlert formError}

    <form
      method="POST"
      action={form.submitPath}
      data-refresh-path={form.submitPath}
      class="grid items-start gap-6 lg:grid-cols-[minmax(0,1fr)_20rem]"
    >
      <div class="grid gap-6">
        {forEach form.customerPicker renderCustomerPicker}
        {renderServiceFields form}
        {renderDayField form}
        {forEach form.suggestedDay (renderSuggestion form)}
        {renderTimes form}
        {renderNotes form.notes}
      </div>

      {renderSummary submitLabel form}
    </form>
  |]

renderCustomerPicker :: CustomerPicker -> Html
renderCustomerPicker picker =
  [hsx|
    <section class="panel">
      <label for="customerSearch" class="section-title mb-3 block">Cliente</label>

      <div class="flex flex-wrap gap-2">
        <input
          id="customerSearch"
          type="search"
          name="customerSearch"
          value={picker.search}
          placeholder="Nome ou telefone"
          autocomplete="off"
          class="input min-w-48 flex-1"
          data-refreshes-on-enter="true"
        />
        <button type="button" class="btn btn-neutral" data-refreshes-form="true">Buscar</button>
      </div>

      {unless (null customers) customerList}
      {when (picker.search /= "" && null picker.found) nothingFound}
      {when (hiddenCount > 0) moreFound}

      <p class="mt-3"><a href={AdminNewCustomerAction} class="text-link">Cadastrar cliente novo</a></p>
    </section>
  |]
  where
    customers = offeredCustomers picker
    hiddenCount = picker.foundCount - length picker.found

    customerList =
      [hsx|
        <fieldset class="mt-3 grid gap-2">
          <legend class="sr-only">Escolha o cliente</legend>
          {forEach customers renderCustomer}
        </fieldset>
      |]

    nothingFound = [hsx|<p class="muted mt-3">Nenhum cliente encontrado para “{picker.search}”.</p>|]
    moreFound = [hsx|<p class="muted mt-3">Há mais {hiddenCount} na busca.</p>|]

    renderCustomer customer =
      [hsx|
        <label class="choice">
          <input
            type="radio"
            id={"customer-" <> tshow customer.id}
            name="customerId"
            value={tshow customer.id}
            checked={Just customer.id == ((.id) <$> picker.chosen)}
            required="required"
            class="radio radio-primary"
            data-refreshes-times="true"
          />
          <span class="flex-1 font-semibold">{customer.name}</span>
          <span class="text-sm tabular-nums">{formatPhone customer.phone}</span>
        </label>
      |]

renderServiceFields :: BookingForm -> Html
renderServiceFields form =
  [hsx|
    <fieldset class="panel">
      <legend class="sr-only">Serviços</legend>
      <h2 class="section-title mb-3">Serviços</h2>
      {if null form.services then noServices else serviceList}
    </fieldset>
  |]
  where
    noServices = [hsx|<p class="muted">Nenhum serviço está disponível para agendamento agora.</p>|]
    serviceList = [hsx|<div class="grid gap-3">{forEach form.services (renderServiceField form)}</div>|]

renderServiceField :: BookingForm -> Service -> Html
renderServiceField form service =
  [hsx|
    <div>
      <label class="choice">
        <input
          type="checkbox"
          id={"service-" <> tshow service.id}
          name="serviceIds"
          value={tshow service.id}
          checked={isJust choice}
          class="checkbox checkbox-primary"
          data-refreshes-times="true"
        />
        <span class="flex-1">
          <span class="block font-semibold">{service.name}</span>
          <span class="text-sm">{formatDuration service.durationInMinutes}</span>
        </span>
        <span class="font-semibold tabular-nums">{formatPrice service.priceInCents}</span>
      </label>

      {forEach choice (renderProfessionalField form service)}
    </div>
  |]
  where
    choice = choiceOf form service

choiceOf :: BookingForm -> Service -> Maybe ServiceChoice
choiceOf form service = find (\choice -> choice.serviceId == service.id) form.choices

renderProfessionalField :: BookingForm -> Service -> ServiceChoice -> Html
renderProfessionalField form service choice =
  [hsx|
    <label class="mt-2 mb-1 flex flex-wrap items-center gap-3 pl-4">
      <span class="text-sm font-semibold">Profissional</span>
      <select id={fieldName} name={fieldName} class="select w-56" data-refreshes-times="true">
        <option value="">Sem preferência</option>
        {forEach profiles renderOption}
      </select>
    </label>
  |]
  where
    fieldName = "professional-" <> tshow service.id
    profiles = fromMaybe [] (lookup service.id form.professionalsByService)

    renderOption profile =
      [hsx|
        <option value={tshow profile.professional.id} selected={Just profile.professional.id == choice.preferredProfessionalId}>
          {profile.user.name}
        </option>
      |]

renderDayField :: BookingForm -> Html
renderDayField form =
  [hsx|
    <section class="panel">
      <label for="day" class="section-title mb-3 block">Dia</label>
      <input
        id="day"
        name="day"
        type="date"
        min={tshow form.today}
        value={maybe "" tshow form.day}
        required="required"
        class="input w-full sm:w-56"
        data-refreshes-times="true"
      />
    </section>
  |]

renderSuggestion :: BookingForm -> Day -> Html
renderSuggestion form suggestedDay =
  [hsx|
    <section class="flex flex-wrap items-center gap-4 rounded-box bg-accent p-5 text-accent-content">
      <input type="hidden" name="seenSuggestion" value={tshow suggestedDay}/>

      <div class="min-w-60 flex-1">
        <h2 class="section-title">Que tal fazer tudo no mesmo dia?</h2>
        <p class="mt-1">{owner} um agendamento nessa semana, em {formatLongDate suggestedDay}.</p>
      </div>

      <a href={pathWithDay form suggestedDay} class="btn btn-neutral">Marcar para {formatShortDate suggestedDay}</a>
    </section>
  |]
  where
    owner :: Text
    owner = if isJust form.customerPicker then "Esse cliente já tem" else "Você já tem"

pathWithDay :: BookingForm -> Day -> Text
pathWithDay form day = form.submitPath <> "?" <> intercalate "&" parameters
  where
    parameters = customerParameter <> concatMap choiceParameters form.choices <> ["day=" <> tshow day]

    customerParameter = case (form.customerPicker, form.customerId) of
      (Just _, Just customerId) -> ["customerId=" <> tshow customerId]
      _ -> []

    choiceParameters choice = ("serviceIds=" <> tshow choice.serviceId) : professionalParameter choice

    professionalParameter choice = case choice.preferredProfessionalId of
      Just professionalId -> ["professional-" <> tshow choice.serviceId <> "=" <> tshow professionalId]
      Nothing -> []

renderTimes :: BookingForm -> Html
renderTimes form =
  [hsx|
    <fieldset class="panel">
      <legend class="sr-only">Horário</legend>
      <h2 class="section-title mb-3">Horário</h2>
      {times}
    </fieldset>
  |]
  where
    times
      | null form.choices = instruction "Escolha os serviços para ver os horários livres."
      | isNothing form.day = instruction "Escolha o dia para ver os horários livres."
      | null form.starts = instruction "Não há horário livre nesse dia."
      | otherwise = [hsx|<div class="grid grid-cols-3 gap-2 sm:grid-cols-5">{forEach form.starts renderTime}</div>|]

    instruction :: Text -> Html
    instruction message = [hsx|<p class="muted">{message}</p>|]

    renderTime start =
      [hsx|
        <label class="time-choice">
          <input
            type="radio"
            id={"start-" <> inputDateTime start}
            name="startsAt"
            value={inputDateTime start}
            checked={Just start == form.chosenStart}
            required="required"
            class="sr-only"
          />
          {formatHour start}
        </label>
      |]

renderNotes :: Text -> Html
renderNotes notes =
  [hsx|
    <section class="panel">
      <label for="notes" class="section-title mb-3 block">Observações (opcional)</label>
      <textarea id="notes" name="notes" rows="3" maxlength={tshow maximumNotesLength} class="textarea w-full">{notes}</textarea>
    </section>
  |]

renderSummary :: Text -> BookingForm -> Html
renderSummary submitLabel form =
  [hsx|
    <aside class="panel lg:sticky lg:top-6">
      <h2 class="section-title mb-3">Resumo</h2>

      <ul class="grid gap-2">{forEach chosenServices renderChosenService}</ul>
      {when (null chosenServices) noServices}

      <dl class="mt-4 grid gap-2 border-t border-base-300 pt-4">
        {forEach form.day renderDay}
        <div class="flex justify-between gap-3">
          <dt>Duração</dt>
          <dd class="tabular-nums">{formatDuration totalDuration}</dd>
        </div>
        <div class="flex justify-between gap-3 text-lg font-semibold">
          <dt>Total</dt>
          <dd class="tabular-nums">{formatPrice totalPrice}</dd>
        </div>
      </dl>

      <button type="submit" class="btn btn-primary btn-block mt-5">{submitLabel}</button>
    </aside>
  |]
  where
    noServices = [hsx|<p class="muted">Nenhum serviço escolhido.</p>|]
    chosenServices = filter (isJust . choiceOf form) form.services
    totalDuration = sum (map (.durationInMinutes) chosenServices)
    totalPrice = sum (map (agreedPriceOf form) chosenServices)

    renderChosenService service =
      [hsx|
        <li class="flex justify-between gap-3">
          <span>{service.name}</span>
          <span class="tabular-nums">{formatPrice (agreedPriceOf form service)}</span>
        </li>
      |]

    renderDay day =
      [hsx|
        <div class="flex justify-between gap-3">
          <dt>Dia</dt>
          <dd class="text-right">{formatLongDate day}</dd>
        </div>
      |]

agreedPriceOf :: BookingForm -> Service -> Int
agreedPriceOf form service =
  maybe [] keptServices form.editedDetails
    |> find (\bookedService -> bookedService.service.id == service.id)
    |> maybe service.priceInCents (\bookedService -> bookedService.record.priceInCents)
