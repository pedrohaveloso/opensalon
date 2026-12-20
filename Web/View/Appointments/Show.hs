module Web.View.Appointments.Show where

import Application.Booking.Details
import Application.Booking.Rules
import Web.View.Component.Appointment
import Web.View.Prelude

data ShowView = ShowView
  { details :: AppointmentDetails,
    settings :: SalonSetting,
    today :: Day
  }

instance View ShowView where
  beforeRender _ = setTitle "Agendamento"

  html ShowView {details, settings, today} =
    [hsx|
      {backLink (pathTo AppointmentsAction) "Meus agendamentos"}
      {pageHeader "Seu agendamento" (when canChange changeActions)}

      {appointmentSummary details (\bookedService -> serviceStatusBadge bookedService.record.status)}

      {when canChange changeNotice}
    |]
    where
      appointmentDay = details.appointment.startsAt.localDay
      deadline = settings.changeDeadlineInDays
      isChangeable = canBeRescheduled details.appointment.status (serviceStatuses details)
      canChange = isChangeable && isWithinChangeDeadline deadline today appointmentDay

      changeActions =
        [hsx|
          <a href={EditAppointmentAction details.appointment.id} class="btn btn-primary">Alterar</a>
          {confirmedAction cancelPath "Cancelar" "O horário volta a ficar livre para outras pessoas." "Cancelar agendamento"}
        |]

      cancelPath = pathTo (CancelAppointmentAction details.appointment.id)

      changeNotice =
        [hsx|<p class="muted mt-5">Você pode alterar ou cancelar pelo site até {formatLongDate (lastDayToChange deadline appointmentDay)}.</p>|]
