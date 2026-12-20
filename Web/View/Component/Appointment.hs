module Web.View.Component.Appointment where

import Application.Booking.Details
import Application.Booking.Rules
import Web.View.Prelude

progressLabel :: AppointmentProgress -> Text
progressLabel = \case
  AwaitingConfirmation -> "Aguardando confirmação"
  Scheduled -> "Confirmado"
  InService -> "Em atendimento"
  Finished -> "Concluído"
  Missed -> "Cliente faltou"
  Cancelled -> "Cancelado"

progressBadge :: AppointmentProgress -> Html
progressBadge progress = [hsx|<span class={"tag " <> badgeColor}>{progressLabel progress}</span>|]
  where
    badgeColor :: Text
    badgeColor = case progress of
      AwaitingConfirmation -> "bg-warning text-warning-content"
      Scheduled -> "bg-success text-success-content"
      InService -> "bg-info text-info-content"
      Finished -> "bg-base-300 text-base-content"
      Missed -> "bg-error text-error-content"
      Cancelled -> "bg-error text-error-content"

serviceStatusLabel :: AppointmentServiceStatus -> Text
serviceStatusLabel = \case
  AppointmentServiceStatusPending -> "A fazer"
  InProgress -> "Em andamento"
  Completed -> "Concluído"
  AppointmentServiceStatusCancelled -> "Cancelado"
  NoShow -> "Cliente faltou"

serviceStatusBadge :: AppointmentServiceStatus -> Html
serviceStatusBadge status = [hsx|<span class={"tag " <> badgeColor}>{serviceStatusLabel status}</span>|]
  where
    badgeColor :: Text
    badgeColor = case status of
      AppointmentServiceStatusPending -> "bg-secondary text-secondary-content"
      InProgress -> "bg-info text-info-content"
      Completed -> "bg-success text-success-content"
      AppointmentServiceStatusCancelled -> "bg-base-300 text-base-content"
      NoShow -> "bg-error text-error-content"

serviceStatusForm :: Text -> [AppointmentServiceStatus] -> AppointmentService -> Html
serviceStatusForm path statuses appointmentService =
  [hsx|
    <form method="POST" action={path} class="flex items-center gap-2">
      <select name="status" class="select w-40" aria-label="Status do serviço">
        {forEach statuses renderOption}
      </select>
      <button type="submit" class="btn btn-surface">Salvar</button>
    </form>
  |]
  where
    renderOption status =
      [hsx|
        <option value={inputValue status} selected={status == appointmentService.status}>
          {serviceStatusLabel status}
        </option>
      |]

serviceNames :: AppointmentDetails -> Text
serviceNames details =
  relevantServices details
    |> map (\bookedService -> bookedService.service.name)
    |> intercalate ", "

renderBookedServices :: [BookedService] -> (BookedService -> Html) -> Html
renderBookedServices bookedServices renderStatus =
  [hsx|<ul class="divide-y divide-base-300">{forEach bookedServices renderBookedService}</ul>|]
  where
    renderBookedService bookedService =
      [hsx|
        <li class="flex flex-wrap items-center gap-x-6 gap-y-3 py-4">
          <span class="font-semibold tabular-nums">
            {formatHour bookedService.record.startsAt} às {formatHour bookedService.record.endsAt}
          </span>

          <div class="min-w-48 flex-1">
            <p class="font-semibold">{bookedService.service.name}</p>
            <p class="muted text-sm">Com {bookedService.professionalName}</p>
          </div>

          <span class="tabular-nums">{formatPrice bookedService.record.priceInCents}</span>
          {renderStatus bookedService}
        </li>
      |]

appointmentSummary :: AppointmentDetails -> (BookedService -> Html) -> Html
appointmentSummary details renderStatus =
  [hsx|
    <div class="panel">
      <div class="flex flex-wrap items-center justify-between gap-3 border-b border-base-300 pb-4">
        <h2 class="section-title">{capitalize (formatDateTime details.appointment.startsAt)}</h2>
        {progressBadge (progressOfDetails details)}
      </div>

      {renderBookedServices details.bookedServices renderStatus}

      <p class="flex justify-between border-t border-base-300 pt-4 text-lg font-semibold">
        <span>Total</span>
        <span class="tabular-nums">{formatPrice (totalInCents details)}</span>
      </p>

      {when (details.appointment.notes /= "") notes}
    </div>
  |]
  where
    notes =
      [hsx|
        <div class="mt-4 rounded-field bg-base-200 p-4">
          <h3 class="font-semibold">Observações</h3>
          <p class="mt-1 whitespace-pre-line">{details.appointment.notes}</p>
        </div>
      |]

periodFields :: Maybe Day -> Maybe Day -> Html
periodFields firstDay lastDay =
  [hsx|
    <label>
      <span class="field-label">De</span>
      <input type="date" name="from" value={maybe "" tshow firstDay} class="input"/>
    </label>

    <label>
      <span class="field-label">Até</span>
      <input type="date" name="to" value={maybe "" tshow lastDay} class="input"/>
    </label>
  |]

weekNavigation :: Text -> Day -> Html
weekNavigation path firstDay =
  [hsx|
    <a href={weekPath (addDays (-7) firstDay)} class="btn btn-surface">{icon "chevron-left" "size-4"} Semana anterior</a>
    <a href={path} class="btn btn-surface">Essa semana</a>
    <a href={weekPath (addDays 7 firstDay)} class="btn btn-surface">Próxima semana {icon "chevron-right" "size-4"}</a>
  |]
  where
    weekPath day = path <> "?week=" <> tshow day
