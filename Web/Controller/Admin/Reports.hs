module Web.Controller.Admin.Reports where

import Application.Booking.Rules
import Application.Clock
import Application.Report.WeeklyPerformance
import Web.Controller.Prelude
import Web.View.Admin.WeeklyReport

instance Controller AdminReportsController where
  beforeAction = requireAdmin

  action AdminWeeklyReportAction = liveUpdates do
    today <- currentSalonDay
    let requestedDay = fromMaybe today (parseDate (paramOrDefault "" "week"))

    performance <- fetchWeeklyPerformance (firstDayOfWeek requestedDay)
    render WeeklyReportView {performance, today}
