module Web.Controller.Admin.Dashboard where

import Application.Booking.Conflicts
import Application.Booking.Details
import Application.Booking.Period
import Application.Booking.Rules
import Application.Clock
import Application.Report.WeeklyPerformance
import Web.Controller.Prelude
import Web.View.Admin.Dashboard

instance Controller AdminDashboardController where
  beforeAction = requireAdmin

  action AdminDashboardAction = autoRefresh do
    today <- currentSalonDay

    todayAppointments <-
      query @Appointment
        |> filterWhereNot (#status, AppointmentStatusCancelled)
        |> startingWithin Period {firstDay = Just today, lastDay = Just today}
        |> orderByAsc #startsAt
        |> fetch
        >>= fetchDetails

    pendingAppointments <-
      query @Appointment
        |> filterWhere (#status, AppointmentStatusPending)
        |> startingWithin Period {firstDay = Just today, lastDay = Nothing}
        |> orderByAsc #startsAt
        |> fetch
        >>= fetchDetails

    conflictingAppointmentIds <- fetchConflictingAppointmentIds
    performance <- fetchWeeklyPerformance (firstDayOfWeek today)
    hasBusinessHours <- query @BusinessHour |> fetchExists
    hasProfessionals <- query @Professional |> filterWhere (#isActive, True) |> fetchExists
    hasServices <- query @Service |> fetchExists

    render
      DashboardView
        { today,
          todayAppointments,
          pendingAppointments,
          conflictCount = length conflictingAppointmentIds,
          performance,
          hasBusinessHours,
          hasProfessionals,
          hasServices
        }
