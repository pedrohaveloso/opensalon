module Web.View.Admin.Dashboard where

import Application.Booking.Details
import Application.Report.WeeklyPerformance
import Web.View.Component.Appointment
import Web.View.Prelude

data DashboardView = DashboardView
  { today :: Day,
    todayAppointments :: [AppointmentDetails],
    pendingAppointments :: [AppointmentDetails],
    conflictCount :: Int,
    performance :: WeeklyPerformance,
    hasBusinessHours :: Bool,
    hasProfessionals :: Bool,
    hasServices :: Bool
  }

instance View DashboardView where
  beforeRender _ = setTitle "Início"

  html DashboardView {today, todayAppointments, pendingAppointments, conflictCount, performance, hasBusinessHours, hasProfessionals, hasServices} =
    [hsx|
      {pageHeader (capitalize (formatLongDate today)) newAppointmentLink}

      {unless isReady setupSteps}
      {when (conflictCount > 0) conflictAlert}

      <div class="grid items-start gap-6 xl:grid-cols-[minmax(0,1fr)_20rem]">
        <div class="grid gap-6">
          <section class="panel">
            <h2 class="section-title mb-2">Aguardando confirmação</h2>
            {renderPending pendingAppointments}
          </section>

          <section class="panel">
            <h2 class="section-title mb-2">Agenda de hoje</h2>
            {renderToday todayAppointments}
          </section>
        </div>

        {renderWeekSummary performance}
      </div>
    |]
    where
      isReady = hasBusinessHours && hasProfessionals && hasServices
      newAppointmentLink = [hsx|<a href={AdminNewAppointmentAction} class="btn btn-primary">Novo agendamento</a>|]

      setupSteps =
        [hsx|
          <section class="panel mb-6">
            <h2 class="section-title">O que falta para receber agendamentos</h2>
            <ul class="mt-3 grid gap-2">
              {unless hasServices (renderStep (pathTo AdminNewServiceAction) "Cadastrar os serviços e preços")}
              {unless hasProfessionals (renderStep (pathTo AdminProfessionalsAction) "Cadastrar quem atende e os horários de trabalho")}
              {unless hasBusinessHours (renderStep (pathTo AdminEditBusinessHoursAction) "Definir o horário de funcionamento do salão")}
            </ul>
          </section>
        |]

      renderStep :: Text -> Text -> Html
      renderStep path label = [hsx|<li><a href={path} class="text-link">{label}</a></li>|]

      conflictAlert =
        [hsx|
          <div class="alert alert-warning mb-6">
            {icon "triangle-alert" "size-5"}
            <span>{conflictMessage}</span>
            <a href={pathTo AdminAppointmentsAction <> "?conflict=1"} class="btn btn-surface btn-sm">Ver agendamentos</a>
          </div>
        |]

      conflictMessage :: Text
      conflictMessage
        | conflictCount == 1 = "1 agendamento está fora dos horários de atendimento."
        | otherwise = tshow conflictCount <> " agendamentos estão fora dos horários de atendimento."

renderPending :: [AppointmentDetails] -> Html
renderPending [] = [hsx|<p class="muted">Nenhum pedido esperando resposta.</p>|]
renderPending appointments = [hsx|<ul class="divide-y divide-base-300">{forEach appointments renderPendingAppointment}</ul>|]

renderPendingAppointment :: AppointmentDetails -> Html
renderPendingAppointment details =
  [hsx|
    <li class="flex flex-wrap items-center gap-4 py-4">
      <a href={AdminShowAppointmentAction details.appointment.id} class="min-w-56 flex-1 hover:text-brand">
        <p class="font-semibold">{details.customer.name}</p>
        <p>{capitalize (formatDateTime details.appointment.startsAt)}</p>
        <p class="muted text-sm">{serviceNames details}</p>
      </a>
      {actionButton (pathTo (AdminConfirmAppointmentAction details.appointment.id)) "btn-primary" "Confirmar"}
    </li>
  |]

renderToday :: [AppointmentDetails] -> Html
renderToday [] = [hsx|<p class="muted">Nenhum agendamento para hoje.</p>|]
renderToday appointments = [hsx|<ul class="divide-y divide-base-300">{forEach appointments renderTodayAppointment}</ul>|]

renderTodayAppointment :: AppointmentDetails -> Html
renderTodayAppointment details =
  [hsx|
    <li>
      <a href={AdminShowAppointmentAction details.appointment.id} class="flex flex-wrap items-center gap-x-5 gap-y-2 py-4 hover:text-brand">
        <span class="font-semibold tabular-nums">{formatHour details.appointment.startsAt}</span>
        <div class="min-w-48 flex-1">
          <p class="font-semibold">{details.customer.name}</p>
          <p class="muted text-sm">{serviceNames details}</p>
        </div>
        {progressBadge (progressOfDetails details)}
      </a>
    </li>
  |]

renderWeekSummary :: WeeklyPerformance -> Html
renderWeekSummary performance =
  [hsx|
    <section class="panel">
      <h2 class="section-title mb-3">Essa semana</h2>
      <dl class="grid gap-2">
        {renderSummaryLine "Faturamento" (formatPrice performance.totals.revenueInCents)}
        {renderSummaryLine "Serviços concluídos" (tshow performance.totals.completedCount)}
        {renderSummaryLine "Serviços em aberto" (tshow performance.totals.openCount)}
        {renderSummaryLine "Faltas" (tshow performance.totals.missedCount)}
      </dl>
      <p class="mt-5"><a href={AdminWeeklyReportAction} class="text-link">Ver desempenho</a></p>
    </section>
  |]

renderSummaryLine :: Text -> Text -> Html
renderSummaryLine label value =
  [hsx|
    <div class="flex justify-between gap-4">
      <dt>{label}</dt>
      <dd class="font-semibold tabular-nums">{value}</dd>
    </div>
  |]
