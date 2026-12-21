module Web.View.Admin.Appointments.Show where

import Application.Booking.Details
import Application.Booking.Rules
import Web.View.Component.Appointment
import Web.View.Layout (phoneLink)
import Web.View.Prelude

data ShowView = ShowView
  { details :: AppointmentDetails,
    hasConflict :: Bool
  }

instance View ShowView where
  beforeRender _ = setTitle "Agendamento"

  html ShowView {details, hasConflict} =
    [hsx|
      {backLink (pathTo AdminAppointmentsAction) "Agendamentos"}
      {pageHeader ("Agendamento de " <> details.customer.name) actions}
      {when hasConflict conflictAlert}

      <div class="grid items-start gap-6 xl:grid-cols-[minmax(0,1fr)_20rem]">
        {appointmentSummary details renderStatusControl}
        {renderCustomer details.customer}
      </div>
    |]
    where
      appointmentId = details.appointment.id
      isPending = details.appointment.status == AppointmentStatusPending

      actions =
        [hsx|
          {when isPending confirmButton}
          {when (canBeRescheduled details.appointment.status (serviceStatuses details)) editLink}
          {when (canBeCancelled details.appointment.status (serviceStatuses details)) cancelButton}
        |]

      confirmButton = actionButton (pathTo (AdminConfirmAppointmentAction appointmentId)) "btn-primary" "Confirmar"
      editLink = [hsx|<a href={AdminEditAppointmentAction appointmentId} class="btn btn-surface">Alterar</a>|]

      cancelButton =
        confirmedAction
          (pathTo (AdminCancelAppointmentAction appointmentId))
          "Cancelar"
          "O horário fica livre e o cliente é avisado por e-mail."
          "Cancelar agendamento"

      conflictAlert =
        [hsx|
          <div class="alert alert-warning mb-6">
            {icon "triangle-alert" "size-5"}
            <span>Esse horário está fora do atendimento do salão ou do profissional.</span>
          </div>
        |]

      renderStatusControl bookedService
        | details.appointment.status == Confirmed && bookedService.record.status /= AppointmentServiceStatusCancelled =
            serviceStatusForm (pathTo (AdminUpdateAppointmentServiceAction bookedService.record.id)) allEnumValues bookedService.record
        | otherwise = serviceStatusBadge bookedService.record.status

renderCustomer :: User -> Html
renderCustomer customer =
  [hsx|
    <section class="panel">
      <h2 class="section-title mb-3">Cliente</h2>
      <p class="font-semibold">{customer.name}</p>
      <p class="mt-1">{phoneLink customer.phone}</p>
      {forEach customer.email renderEmail}
      <p class="mt-4"><a href={AdminShowCustomerAction customer.id} class="text-link">Ver histórico</a></p>
    </section>
  |]
  where
    renderEmail email = [hsx|<p class="mt-1 break-words">{email}</p>|]
