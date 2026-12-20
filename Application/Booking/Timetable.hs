module Application.Booking.Timetable where

import Application.Booking.Availability
import Generated.Types
import IHP.ControllerPrelude

data Timetable = Timetable
  { professionals :: [Professional],
    professionalServices :: [ProfessionalService],
    businessHours :: [BusinessHour],
    schedules :: [ProfessionalSchedule],
    closures :: [Closure],
    bookedServices :: [AppointmentService]
  }

fetchTimetable :: (?modelContext :: ModelContext) => Day -> Day -> IO Timetable
fetchTimetable firstDay lastDay = do
  let periodStart = (wholeDay firstDay).startsAt
  let periodEnd = (wholeDay lastDay).endsAt

  professionals <- query @Professional |> filterWhere (#isActive, True) |> orderByAsc #createdAt |> fetch
  professionalServices <- query @ProfessionalService |> fetch
  businessHours <- query @BusinessHour |> fetch
  schedules <- query @ProfessionalSchedule |> fetch

  closures <-
    query @Closure
      |> filterWhereLessThan (#startsAt, periodEnd)
      |> filterWhereGreaterThan (#endsAt, periodStart)
      |> fetch

  bookedServices <-
    query @AppointmentService
      |> filterWhereNot (#status, AppointmentServiceStatusCancelled)
      |> filterWhereLessThan (#startsAt, periodEnd)
      |> filterWhereGreaterThan (#endsAt, periodStart)
      |> fetch

  pure Timetable {professionals, professionalServices, businessHours, schedules, closures, bookedServices}

fetchAgendas :: (?modelContext :: ModelContext) => Day -> Maybe (Id Appointment) -> IO [ProfessionalAgenda]
fetchAgendas day ignoredAppointmentId = agendasOn day ignoredAppointmentId <$> fetchTimetable day day

agendasOn :: Day -> Maybe (Id Appointment) -> Timetable -> [ProfessionalAgenda]
agendasOn day ignoredAppointmentId timetable = map buildAgenda timetable.professionals
  where
    weekday = fromEnum (dayOfWeek day)
    businessHour = find (\businessHour -> businessHour.weekday == weekday) timetable.businessHours
    isOnThisDay = overlaps (wholeDay day)

    buildAgenda professional =
      ProfessionalAgenda
        { professionalId = professional.id,
          offeredServiceIds =
            timetable.professionalServices
              |> filter (\professionalService -> professionalService.professionalId == professional.id)
              |> map (.serviceId),
          workingHours = do
            openingHours <- businessHour
            schedule <- find (\schedule -> schedule.professionalId == professional.id && schedule.weekday == weekday) timetable.schedules
            sharedHours day (openingHours.opensAt, openingHours.closesAt) (schedule.opensAt, schedule.closesAt),
          closedSpans =
            timetable.closures
              |> filter (\closure -> maybe True (== professional.id) closure.professionalId)
              |> map (\closure -> TimeSpan {startsAt = closure.startsAt, endsAt = closure.endsAt})
              |> filter isOnThisDay,
          bookedSpans =
            timetable.bookedServices
              |> filter (\booked -> booked.professionalId == professional.id)
              |> filter (\booked -> Just booked.appointmentId /= ignoredAppointmentId)
              |> map timeSpanOf
              |> filter isOnThisDay
        }

timeSpanOf :: AppointmentService -> TimeSpan
timeSpanOf appointmentService =
  TimeSpan {startsAt = appointmentService.startsAt, endsAt = appointmentService.endsAt}
