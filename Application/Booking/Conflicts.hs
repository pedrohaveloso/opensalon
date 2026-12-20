module Application.Booking.Conflicts where

import Application.Booking.Availability
import Application.Booking.Timetable
import Application.Clock (currentSalonTime)
import Generated.Types
import IHP.ControllerPrelude

fetchConflictingAppointmentIds :: (?modelContext :: ModelContext) => IO [Id Appointment]
fetchConflictingAppointmentIds = do
  now <- currentSalonTime

  upcomingServices <-
    query @AppointmentService
      |> filterWhere (#status, AppointmentServiceStatusPending)
      |> filterWhereGreaterThanOrEqualTo (#startsAt, now)
      |> orderByAsc #startsAt
      |> fetch

  let days = upcomingServices |> map dayOf |> nub

  case (head days, last days) of
    (Just firstDay, Just lastDay) -> do
      timetable <- fetchTimetable firstDay lastDay

      let conflictsOn day =
            upcomingServices
              |> filter (\service -> dayOf service == day)
              |> filter (hasConflict (agendasOn day Nothing timetable))

      days
        |> concatMap conflictsOn
        |> map (.appointmentId)
        |> nub
        |> pure
    _ -> pure []
  where
    dayOf service = service.startsAt.localDay

hasConflict :: [ProfessionalAgenda] -> AppointmentService -> Bool
hasConflict agendas appointmentService =
  agendas
    |> find (\agenda -> agenda.professionalId == appointmentService.professionalId)
    |> maybe True (not . isWorkingDuring (timeSpanOf appointmentService))
