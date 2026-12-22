module Web.Controller.Schedule where

import Application.Booking.Details
import Application.Booking.Rules
import Application.Clock
import Web.Controller.Prelude
import Web.Form.ServiceStatus
import Web.View.Schedule.Index

instance Controller ScheduleController where
  beforeAction = requireLogin

  action ScheduleAction = liveUpdates do
    professional <- requireOwnProfessional
    today <- currentSalonDay
    let firstDay = firstDayOfWeek (fromMaybe today (parseDate (paramOrDefault "" "week")))

    ownServices <-
      query @AppointmentService
        |> filterWhere (#professionalId, professional.id)
        |> filterWhereNot (#status, AppointmentServiceStatusCancelled)
        |> filterWhereGreaterThanOrEqualTo (#startsAt, LocalTime firstDay midnight)
        |> filterWhereLessThan (#startsAt, LocalTime (addDays 7 firstDay) midnight)
        |> fetch

    appointments <-
      query @Appointment
        |> filterWhereIn (#id, nub (map (.appointmentId) ownServices))
        |> orderByAsc #startsAt
        |> fetch
        >>= fetchDetails

    render IndexView {professional, appointments, firstDay, today}
  action UpdateScheduledServiceAction {appointmentServiceId} = do
    professional <- requireOwnProfessional
    appointmentService <- fetch appointmentServiceId
    accessDeniedUnless (appointmentService.professionalId == professional.id)

    let status = param @AppointmentServiceStatus "status"
    accessDeniedWhen (status == AppointmentServiceStatusCancelled)

    updateServiceStatus appointmentService status
    redirectBackWithFallback (pathTo ScheduleAction)

requireOwnProfessional :: (?modelContext :: ModelContext, ?request :: Request, ?respond :: Respond) => IO Professional
requireOwnProfessional =
  fetchProfessionalOf currentUser >>= \case
    Just professional
      | professional.isActive -> pure professional
      | otherwise -> do
          setErrorMessage "Seu acesso à agenda está desativado."
          earlyReturn (redirectToPath (if currentUser.accessRole == Admin then "/admin" else pathTo EditProfileAction))
    Nothing -> do
      accessDeniedUnless False
      error "Usuário sem agenda de atendimento"
