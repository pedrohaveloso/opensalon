module Web.View.Appointments.Index where

import Application.Booking.Details
import Application.Booking.Period
import Web.View.Component.Appointment
import Web.View.Prelude

data IndexView = IndexView
  { appointments :: [AppointmentDetails],
    period :: Period,
    today :: Day
  }

instance View IndexView where
  beforeRender _ = setTitle "Meus agendamentos"

  html IndexView {appointments, period, today} =
    [hsx|
      {pageHeader "Meus agendamentos" newAppointmentLink}

      <form method="GET" action={AppointmentsAction} class="mb-8 flex flex-wrap items-end gap-3">
        {periodFields period.firstDay period.lastDay}
        <button type="submit" class="btn btn-surface">Filtrar período</button>
        {when hasPeriod clearLink}
      </form>

      {if null appointments then noAppointments else appointmentLists}
    |]
    where
      hasPeriod = isJust period.firstDay || isJust period.lastDay
      isUpcoming details = details.appointment.startsAt.localDay >= today && details.appointment.status /= AppointmentStatusCancelled
      (upcoming, history) = partition isUpcoming appointments

      newAppointmentLink = [hsx|<a href={NewAppointmentAction} class="btn btn-primary">Agendar</a>|]
      clearLink = [hsx|<a href={AppointmentsAction} class="btn btn-ghost">Limpar</a>|]

      noAppointments
        | hasPeriod = emptyState "Nada nesse período" mempty
        | otherwise = emptyState "Você ainda não tem agendamentos" newAppointmentLink

      appointmentLists =
        [hsx|
          {unless (null upcoming) (renderList "Próximos" (reverse upcoming))}
          {unless (null history) (renderList "Histórico" history)}
        |]

renderList :: Text -> [AppointmentDetails] -> Html
renderList title appointments =
  [hsx|
    <section class="mb-10">
      <h2 class="section-title mb-3">{title}</h2>
      <ul class="divide-y divide-base-300 rounded-box border border-base-300 bg-base-100">
        {forEach appointments renderAppointment}
      </ul>
    </section>
  |]

renderAppointment :: AppointmentDetails -> Html
renderAppointment details =
  [hsx|
    <li>
      <a href={ShowAppointmentAction details.appointment.id} class="flex flex-wrap items-center gap-x-6 gap-y-2 px-5 py-4 hover:bg-base-200">
        <div class="min-w-56 flex-1">
          <p class="font-semibold">{capitalize (formatDateTime details.appointment.startsAt)}</p>
          <p class="muted">{serviceNames details}</p>
        </div>

        <span class="muted text-sm tabular-nums">{formatDate details.appointment.startsAt.localDay}</span>
        <span class="font-semibold tabular-nums">{formatPrice (totalInCents details)}</span>
        {progressBadge (progressOfDetails details)}
      </a>
    </li>
  |]
