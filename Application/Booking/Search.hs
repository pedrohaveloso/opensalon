module Application.Booking.Search where

import Application.Booking.Details
import Application.Booking.Period
import Application.Helper.Format (onlyDigits)
import Application.Pagination
import Generated.Types
import IHP.ControllerPrelude
import IHP.TypedSql (sqlQueryTyped, typedSql)

data AppointmentFilters = AppointmentFilters
  { period :: Period,
    status :: Maybe AppointmentStatus,
    professionalId :: Maybe (Id Professional),
    search :: Text,
    onlyConflicts :: Bool
  }

fetchAppointmentPage :: (?modelContext :: ModelContext, ?request :: Request) => AppointmentFilters -> [Id Appointment] -> Int -> IO (ResultPage AppointmentDetails)
fetchAppointmentPage filters conflictingAppointmentIds number = do
  forEach ["appointments", "appointment_services", "users"] trackTableRead
  loadPage number (searchAppointments filters conflictingAppointmentIds) fetchDetailsInOrder

fetchDetailsInOrder :: (?modelContext :: ModelContext) => [Id Appointment] -> IO [AppointmentDetails]
fetchDetailsInOrder appointmentIds =
  query @Appointment
    |> filterWhereIn (#id, appointmentIds)
    |> orderByDesc #startsAt
    |> orderByAsc #id
    |> fetch
    >>= fetchDetails

searchAppointments :: (?modelContext :: ModelContext) => AppointmentFilters -> [Id Appointment] -> Int -> IO [Match (Id Appointment)]
searchAppointments filters conflictingAppointmentIds skipped = do
  let periodStart = LocalTime (fromMaybe (fromGregorian 1 1 1) filters.period.firstDay) midnight
  let periodEnd = LocalTime (addDays 1 (fromMaybe (fromGregorian 9999 1 1) filters.period.lastDay)) midnight
  let statuses = maybe allEnumValues pure filters.status
  let professionalIds = maybe [] pure filters.professionalId
  let onlyConflicts = filters.onlyConflicts
  let name = filters.search
  let digits = onlyDigits filters.search

  rows <-
    sqlQueryTyped
      [typedSql|
        SELECT appointments.id, COALESCE(COUNT(*) OVER (), 0) AS total
        FROM appointments
        INNER JOIN users ON users.id = appointments.customer_id
        WHERE appointments.starts_at >= ${periodStart}
          AND appointments.starts_at < ${periodEnd}
          AND appointments.status = ANY(${statuses})
          AND (NOT ${onlyConflicts} OR appointments.id = ANY(${conflictingAppointmentIds}))
          AND (
            strpos(lower(users.name COLLATE "und-x-icu"), lower(${name}::text COLLATE "und-x-icu")) > 0
            OR (${digits}::text <> '' AND strpos(users.phone, ${digits}::text) > 0)
          )
          AND (
            cardinality(${professionalIds}::uuid[]) = 0
            OR EXISTS (
              SELECT 1
              FROM appointment_services
              WHERE appointment_services.appointment_id = appointments.id
                AND appointment_services.professional_id = ANY(${professionalIds}::uuid[])
            )
          )
        ORDER BY appointments.starts_at DESC, appointments.id
        LIMIT ${itemsPerPage}::int
        OFFSET ${skipped}::int
      |]

  pure (map (\row -> Match {recordId = row.id, total = fromIntegral row.total}) rows)
