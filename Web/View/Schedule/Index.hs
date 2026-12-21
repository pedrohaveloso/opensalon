module Web.View.Schedule.Index where

import Application.Booking.Details
import Web.View.Component.Appointment
import Web.View.Prelude

data IndexView = IndexView
  { professional :: Professional,
    appointments :: [AppointmentDetails],
    firstDay :: Day,
    today :: Day
  }

data ScheduledService = ScheduledService
  { details :: AppointmentDetails,
    bookedService :: BookedService
  }

instance View IndexView where
  beforeRender _ = setTitle "Minha agenda"

  html IndexView {professional, appointments, firstDay, today} =
    [hsx|
      {pageHeader "Minha agenda" (weekNavigation (pathTo ScheduleAction) firstDay)}
      <div class="grid gap-8">{forEach [firstDay .. addDays 6 firstDay] renderDay}</div>
    |]
    where
      scheduledServices = sortOn (.bookedService.record.startsAt) (concatMap ownServices appointments)

      ownServices details =
        keptServices details
          |> filter (\bookedService -> bookedService.record.professionalId == professional.id)
          |> map (\bookedService -> ScheduledService {details, bookedService})

      servicesOn day = filter (\scheduled -> scheduled.bookedService.record.startsAt.localDay == day) scheduledServices

      todayTag = [hsx|<span class="tag bg-primary text-primary-content">Hoje</span>|]

      renderDay day =
        [hsx|
          <section>
            <h2 class="section-title mb-3 flex flex-wrap items-center gap-3">
              {capitalize (formatLongDate day)}
              {when (day == today) todayTag}
            </h2>
            {renderServicesOfDay (servicesOn day)}
          </section>
        |]

renderServicesOfDay :: [ScheduledService] -> Html
renderServicesOfDay [] = [hsx|<p class="muted">Nenhum horário marcado.</p>|]
renderServicesOfDay scheduledServices =
  [hsx|
    <ul class="divide-y divide-base-300 rounded-box border border-base-300 bg-base-100">
      {forEach scheduledServices renderScheduledService}
    </ul>
  |]

renderScheduledService :: ScheduledService -> Html
renderScheduledService ScheduledService {details, bookedService} =
  [hsx|
    <li class="flex flex-wrap items-center gap-x-6 gap-y-3 px-5 py-4">
      <span class="font-semibold tabular-nums">
        {formatHour bookedService.record.startsAt} às {formatHour bookedService.record.endsAt}
      </span>

      <div class="min-w-48 flex-1">
        <p class="font-semibold">{bookedService.service.name}</p>
        <p class="muted">{details.customer.name}, {formatPhone details.customer.phone}</p>
        {when (details.appointment.notes /= "") notes}
      </div>

      {statusControl}
    </li>
  |]
  where
    notes = [hsx|<p class="mt-1 text-sm">{details.appointment.notes}</p>|]
    statusPath = pathTo (UpdateScheduledServiceAction bookedService.record.id)

    statusControl
      | details.appointment.status == Confirmed = serviceStatusForm statusPath professionalStatuses bookedService.record
      | otherwise = progressBadge (progressOfDetails details)

professionalStatuses :: [AppointmentServiceStatus]
professionalStatuses = [AppointmentServiceStatusPending, InProgress, Completed, NoShow]
