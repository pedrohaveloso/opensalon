module Web.View.Admin.Appointments.Index where

import Application.Booking.Details
import Application.Booking.Period
import Application.Booking.Search
import Application.Pagination
import Web.View.Component.Appointment
import Web.View.Prelude

data IndexView = IndexView
  { page :: ResultPage AppointmentDetails,
    conflictingAppointmentIds :: [Id Appointment],
    profiles :: [ProfessionalProfile],
    filters :: AppointmentFilters
  }

instance View IndexView where
  beforeRender _ = setTitle "Agendamentos"

  html IndexView {page, conflictingAppointmentIds, profiles, filters} =
    [hsx|
      {pageHeader "Agendamentos" newAppointmentLink}
      {renderFilters profiles filters}
      {if null page.items then noAppointments else appointmentTable}
    |]
    where
      newAppointmentLink = [hsx|<a href={AdminNewAppointmentAction} class="btn btn-primary">Novo agendamento</a>|]
      noAppointments = emptyState "Nenhum agendamento encontrado" mempty

      appointmentTable =
        [hsx|
          <div class="overflow-x-auto rounded-box border border-base-300 bg-base-100">
            <table class="table">
              <thead>
                <tr>
                  <th>Data</th>
                  <th>Cliente</th>
                  <th>Serviços</th>
                  <th class="text-right">Total</th>
                  <th>Situação</th>
                </tr>
              </thead>
              <tbody>{forEach page.items renderRow}</tbody>
            </table>
          </div>
          {pageNavigation page}
        |]

      renderRow details =
        [hsx|
          <tr class="relative hover:bg-base-200">
            <td class="whitespace-nowrap tabular-nums">
              <a href={AdminShowAppointmentAction details.appointment.id} class="text-link row-link">
                {formatDate details.appointment.startsAt.localDay} {formatHour details.appointment.startsAt}
              </a>
            </td>
            <td>
              <span class="block font-semibold">{details.customer.name}</span>
              <span class="muted whitespace-nowrap">{formatPhone details.customer.phone}</span>
            </td>
            <td>{serviceNames details}</td>
            <td class="text-right whitespace-nowrap tabular-nums">{formatPrice (totalInCents details)}</td>
            <td>
              <div class="flex flex-wrap gap-2">
                {progressBadge (progressOfDetails details)}
                {when (details.appointment.id `elem` conflictingAppointmentIds) conflictBadge}
              </div>
            </td>
          </tr>
        |]

conflictBadge :: Html
conflictBadge = [hsx|<span class="tag bg-error text-error-content">Fora do horário</span>|]

renderFilters :: [ProfessionalProfile] -> AppointmentFilters -> Html
renderFilters profiles filters =
  [hsx|
    <form method="GET" action={AdminAppointmentsAction} class="mb-6 flex flex-wrap items-end gap-3">
      <label>
        <span class="field-label">Cliente</span>
        <input type="search" name="search" value={filters.search} placeholder="Nome ou telefone" class="input"/>
      </label>

      {periodFields filters.period.firstDay filters.period.lastDay}

      <label>
        <span class="field-label">Situação</span>
        <select name="status" class="select">
          <option value="">Todas</option>
          {forEach allEnumValues renderStatusOption}
        </select>
      </label>

      <label>
        <span class="field-label">Profissional</span>
        <select name="professionalId" class="select">
          <option value="">Todos</option>
          {forEach profiles renderProfessionalOption}
        </select>
      </label>

      <label class="flex min-h-11 items-center gap-2">
        <input type="checkbox" name="conflict" value="1" checked={filters.onlyConflicts} class="checkbox checkbox-primary"/>
        Só conflitos
      </label>

      <button type="submit" class="btn btn-surface">Filtrar</button>
    </form>
  |]
  where
    renderStatusOption status =
      [hsx|<option value={inputValue status} selected={Just status == filters.status}>{appointmentStatusLabel status}</option>|]

    renderProfessionalOption profile =
      [hsx|
        <option value={tshow profile.professional.id} selected={Just profile.professional.id == filters.professionalId}>
          {profile.user.name}
        </option>
      |]

appointmentStatusLabel :: AppointmentStatus -> Text
appointmentStatusLabel = \case
  AppointmentStatusPending -> "Pendente"
  Confirmed -> "Confirmado"
  AppointmentStatusCancelled -> "Cancelado"
