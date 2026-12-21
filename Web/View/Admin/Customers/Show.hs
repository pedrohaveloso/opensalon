module Web.View.Admin.Customers.Show where

import Application.Account (hasPassword)
import Application.Booking.Details
import Web.View.Admin.Customers.Index (accessLabel)
import Web.View.Component.Appointment
import Web.View.Layout (phoneLink)
import Web.View.Prelude

data ShowView = ShowView
  { customer :: User,
    appointments :: [AppointmentDetails]
  }

instance View ShowView where
  beforeRender ShowView {customer} = setTitle customer.name

  html ShowView {customer, appointments} =
    [hsx|
      {backLink (pathTo AdminCustomersAction) "Clientes"}
      {pageHeader customer.name actions}

      <div class="grid items-start gap-6 xl:grid-cols-[20rem_minmax(0,1fr)]">
        <section class="panel">
          <h2 class="section-title mb-3">Contato</h2>
          <p>{phoneLink customer.phone}</p>
          <p class="mt-1 break-words">{fromMaybe "Sem e-mail" customer.email}</p>
          {unless (hasPassword customer) pendingAccess}
          {when (isJust customer.email) accessLinkButton}
        </section>

        <section class="panel">
          <h2 class="section-title mb-2">Histórico</h2>
          {if null appointments then noAppointments else history}
        </section>
      </div>
    |]
    where
      actions =
        [hsx|
          <a href={AdminEditCustomerAction customer.id} class="btn btn-surface">Editar</a>
          <a href={pathTo AdminNewAppointmentAction <> "?customerId=" <> tshow customer.id} class="btn btn-primary">Agendar para esse cliente</a>
        |]

      pendingAccess = [hsx|<p class="muted mt-3">{accessLabel customer}</p>|]

      accessLinkButton =
        [hsx|<div class="mt-4">{actionButton (pathTo (AdminSendAccessLinkAction customer.id)) "btn-surface btn-sm" "Enviar link de acesso"}</div>|]

      noAppointments = [hsx|<p class="muted">Esse cliente ainda não tem agendamentos.</p>|]
      history = [hsx|<ul class="divide-y divide-base-300">{forEach appointments renderAppointment}</ul>|]

      renderAppointment details =
        [hsx|
          <li>
            <a href={AdminShowAppointmentAction details.appointment.id} class="flex flex-wrap items-center gap-x-5 gap-y-2 py-4 hover:text-brand">
              <span class="font-semibold tabular-nums">
                {formatDate details.appointment.startsAt.localDay} {formatHour details.appointment.startsAt}
              </span>
              <span class="min-w-40 flex-1">{serviceNames details}</span>
              <span class="tabular-nums">{formatPrice (totalInCents details)}</span>
              {progressBadge (progressOfDetails details)}
            </a>
          </li>
        |]
