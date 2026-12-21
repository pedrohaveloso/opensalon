module Web.View.Admin.WeeklyReport where

import Application.Report.WeeklyPerformance
import Web.View.Component.Appointment (weekNavigation)
import Web.View.Prelude

data WeeklyReportView = WeeklyReportView
  { performance :: WeeklyPerformance,
    today :: Day
  }

instance View WeeklyReportView where
  beforeRender _ = setTitle "Desempenho"

  html WeeklyReportView {performance, today} =
    [hsx|
      {pageHeader "Desempenho da semana" (weekNavigation (pathTo AdminWeeklyReportAction) performance.firstDay)}

      <p class="mb-6 text-lg">
        De {formatDate performance.firstDay} a {formatDate (addDays 6 performance.firstDay)}
      </p>

      <div class="grid items-start gap-6 xl:grid-cols-[minmax(0,1fr)_22rem]">
        {renderRevenueChart today performance}
        {renderTotals performance}
      </div>

      <div class="mt-6 grid items-start gap-6 lg:grid-cols-2">
        {renderRanking "Serviços" performance.services}
        {renderRanking "Profissionais" performance.professionals}
      </div>
    |]

renderRevenueChart :: Day -> WeeklyPerformance -> Html
renderRevenueChart today performance =
  [hsx|
    <section class="panel">
      <h2 class="section-title">Faturamento por dia</h2>
      <p class="mt-1 font-display text-4xl font-bold tabular-nums">{formatPrice performance.totals.revenueInCents}</p>

      <ul class="mt-6 grid gap-3">{forEach performance.days renderDay}</ul>
    </section>
  |]
  where
    highestRevenue = performance.days |> map (.revenueInCents) |> maximum

    renderDay dayRevenue =
      [hsx|
        <li class="grid grid-cols-[5.25rem_minmax(0,1fr)_5.5rem] items-center gap-2 sm:grid-cols-[6.5rem_minmax(0,1fr)_7rem] sm:gap-3">
          <span class={dayClass dayRevenue.day}>
            {capitalize (shortWeekdayName (dayOfWeek dayRevenue.day))}, {formatShortDate dayRevenue.day}
          </span>
          <span class="h-5">
            <span class="block h-full rounded-r-sm bg-primary" style={barWidth dayRevenue.revenueInCents}></span>
          </span>
          <span class="text-right tabular-nums">{formatPrice dayRevenue.revenueInCents}</span>
        </li>
      |]

    dayClass :: Day -> Text
    dayClass day = if day == today then "font-bold" else ""

    barWidth :: Int -> Text
    barWidth revenue
      | highestRevenue == 0 = "width: 0"
      | otherwise = "width: " <> tshow (revenue * 100 `div` highestRevenue) <> "%"

renderTotals :: WeeklyPerformance -> Html
renderTotals performance =
  [hsx|
    <section class="panel">
      <h2 class="section-title mb-3">Atendimentos</h2>
      <table class="w-full">
        <thead>
          <tr class="muted text-sm">
            <th class="pb-2 text-left font-medium">Serviços</th>
            <th class="pb-2 text-right font-medium">Semana</th>
            <th class="pb-2 text-right font-medium">Anterior</th>
          </tr>
        </thead>
        <tbody>
          {renderTotal "Concluídos" (.completedCount)}
          {renderTotal "Em aberto" (.openCount)}
          {renderTotal "Cancelados" (.cancelledCount)}
          {renderTotal "Faltas" (.missedCount)}
        </tbody>
      </table>
    </section>
  |]
  where
    renderTotal :: Text -> (WeekTotals -> Int) -> Html
    renderTotal label count =
      [hsx|
        <tr class="border-t border-base-300">
          <th class="py-2.5 text-left font-normal">{label}</th>
          <td class="py-2.5 text-right font-semibold tabular-nums">{count performance.totals}</td>
          <td class="muted py-2.5 text-right tabular-nums">{count performance.previousTotals}</td>
        </tr>
      |]

renderRanking :: Text -> [RankedItem] -> Html
renderRanking title items =
  [hsx|
    <section class="panel">
      <h2 class="section-title mb-3">{title}</h2>
      {if null items then noItems else ranking}
    </section>
  |]
  where
    noItems = [hsx|<p class="muted">Nenhum serviço concluído nessa semana.</p>|]
    ranking = [hsx|<ul class="divide-y divide-base-300">{forEach items renderItem}</ul>|]

    renderItem item =
      [hsx|
        <li class="flex items-baseline justify-between gap-4 py-3">
          <span>
            <span class="font-semibold">{item.name}</span>
            <span class="muted block text-sm">{completedLabel item.completedCount}</span>
          </span>
          <span class="tabular-nums">{formatPrice item.revenueInCents}</span>
        </li>
      |]

completedLabel :: Int -> Text
completedLabel 1 = "1 serviço concluído"
completedLabel count = tshow count <> " serviços concluídos"
