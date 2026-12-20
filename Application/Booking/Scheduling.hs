module Application.Booking.Scheduling where

import Application.Booking.Availability
import Application.Booking.Rules
import Application.Booking.Timetable
import Application.Clock (currentSalonTime)
import Application.Salon (fetchSalonSettings)
import Generated.Types
import IHP.ControllerPrelude
import IHP.TypedSql (sqlExecTyped, sqlQueryTyped, typedSql)

data ServiceChoice = ServiceChoice
  { serviceId :: Id Service,
    preferredProfessionalId :: Maybe (Id Professional)
  }
  deriving (Eq, Show)

data BookingRequest = BookingRequest
  { customerId :: Id User,
    choices :: [ServiceChoice],
    startsAt :: LocalTime,
    notes :: Text
  }
  deriving (Eq, Show)

data BookingError
  = NoServiceChosen
  | ServiceNotBookable Text
  | TimeNotAvailable
  | AppointmentAlreadyStarted
  | AppointmentNotPending
  | AppointmentNotConfirmed
  | ServiceAlreadyCancelled
  deriving (Eq, Show)

type BookingResult = Either BookingError Appointment

data StatusAfterChange
  = KeepStatus
  | RequireConfirmation
  deriving (Eq, Show)

data ServiceChange
  = ServiceUpdated
  | ServiceCancelled
  | LastServiceCancelled
  deriving (Eq, Show, Enum, Bounded)

fetchAvailableStarts :: (?modelContext :: ModelContext) => Day -> [ServiceChoice] -> Maybe (Id Appointment) -> IO [LocalTime]
fetchAvailableStarts day choices editedAppointmentId = do
  now <- currentSalonTime
  agendas <- fetchAgendas day editedAppointmentId
  requestedServices <- fetchRequestedServices choices

  pure (availableStarts agendas requestedServices now)

fetchRequestedServices :: (?modelContext :: ModelContext) => [ServiceChoice] -> IO [RequestedService]
fetchRequestedServices choices = do
  services <- query @Service |> filterWhereIn (#id, map (.serviceId) choices) |> fetch

  pure (mapMaybe (requestedServiceFrom services) choices)

requestedServiceFrom :: [Service] -> ServiceChoice -> Maybe RequestedService
requestedServiceFrom services choice = do
  service <- find (\service -> service.id == choice.serviceId) services

  pure
    RequestedService
      { serviceId = service.id,
        durationInMinutes = service.durationInMinutes,
        preferredProfessionalId = choice.preferredProfessionalId
      }

fetchSameWeekSuggestion :: (?modelContext :: ModelContext) => Id User -> Day -> Maybe (Id Appointment) -> IO (Maybe Day)
fetchSameWeekSuggestion customerId requestedDay editedAppointmentId = do
  now <- currentSalonTime

  appointments <-
    query @Appointment
      |> filterWhere (#customerId, customerId)
      |> filterWhereNot (#status, AppointmentStatusCancelled)
      |> filterWhereGreaterThanOrEqualTo (#startsAt, LocalTime now.localDay midnight)
      |> fetch

  appointments
    |> filter (\appointment -> Just appointment.id /= editedAppointmentId)
    |> map (\appointment -> appointment.startsAt.localDay)
    |> suggestSameWeekDay now.localDay requestedDay
    |> pure

bookAppointment :: (?modelContext :: ModelContext) => AppointmentStatus -> BookingRequest -> IO BookingResult
bookAppointment status request = withTransaction do
  waitForOtherBookings

  prepareBooking request Nothing >>= \case
    Left bookingError -> pure (Left bookingError)
    Right plannedServices -> do
      appointment <-
        newRecord @Appointment
          |> set #customerId request.customerId
          |> set #status status
          |> set #startsAt request.startsAt
          |> set #notes request.notes
          |> createRecord

      createAppointmentServices appointment [] plannedServices
      pure (Right appointment)

rescheduleAppointment :: (?modelContext :: ModelContext) => StatusAfterChange -> Appointment -> BookingRequest -> IO BookingResult
rescheduleAppointment statusAfterChange staleAppointment request = withTransaction do
  waitForOtherBookings

  appointment <- fetch staleAppointment.id
  appointmentServices <- fetchAppointmentServices appointment
  let newStatus = if statusAfterChange == KeepStatus then appointment.status else AppointmentStatusPending
  let previousServices = filter (\service -> service.status /= AppointmentServiceStatusCancelled) appointmentServices

  if not (canBeRescheduled appointment.status (map (.status) appointmentServices))
    then pure (Left AppointmentAlreadyStarted)
    else
      prepareBooking request (Just appointment) >>= \case
        Left bookingError -> pure (Left bookingError)
        Right plannedServices -> do
          releaseQuantities previousServices
          deleteRecords previousServices
          createAppointmentServices appointment previousServices plannedServices

          appointment
            |> set #status newStatus
            |> set #startsAt request.startsAt
            |> set #notes request.notes
            |> updateRecord
            |> fmap Right

prepareBooking :: (?modelContext :: ModelContext) => BookingRequest -> Maybe Appointment -> IO (Either BookingError [(Service, Assignment)])
prepareBooking request editedAppointment = do
  now <- currentSalonTime
  keptServiceIds <- maybe (pure []) fetchKeptServiceIds editedAppointment
  services <- query @Service |> filterWhereIn (#id, map (.serviceId) request.choices) |> fetch
  agendas <- fetchAgendas request.startsAt.localDay ((.id) <$> editedAppointment)

  let requestedServices = mapMaybe (requestedServiceFrom services) request.choices
  let isAccepted service = isBookable service || service.id `elem` keptServiceIds
  let isOffered = request.startsAt `elem` availableStarts agendas requestedServices now
  let withService assignment = (,assignment) <$> find (\service -> service.id == assignment.serviceId) services

  pure
    if
      | null requestedServices -> Left NoServiceChosen
      | Just service <- find (not . isAccepted) services -> Left (ServiceNotBookable service.name)
      | not isOffered -> Left TimeNotAvailable
      | otherwise ->
          assignProfessionals agendas requestedServices request.startsAt
            |> maybe (Left TimeNotAvailable) (Right . mapMaybe withService)

createAppointmentServices :: (?modelContext :: ModelContext) => Appointment -> [AppointmentService] -> [(Service, Assignment)] -> IO ()
createAppointmentServices appointment previousServices plannedServices =
  forEach plannedServices \(service, assignment) -> do
    holdsQuantity <- takeQuantity service.id

    let agreedPrice =
          previousServices
            |> find (\previous -> previous.serviceId == service.id)
            |> maybe service.priceInCents (.priceInCents)

    newRecord @AppointmentService
      |> set #appointmentId appointment.id
      |> set #serviceId service.id
      |> set #professionalId assignment.professionalId
      |> set #startsAt assignment.timeSpan.startsAt
      |> set #endsAt assignment.timeSpan.endsAt
      |> set #priceInCents agreedPrice
      |> set #holdsQuantity holdsQuantity
      |> createRecord

    pure ()

confirmAppointment :: (?modelContext :: ModelContext) => Appointment -> IO BookingResult
confirmAppointment staleAppointment = withTransaction do
  waitForOtherBookings

  appointment <- fetch staleAppointment.id

  if appointment.status == AppointmentStatusPending
    then Right <$> (appointment |> set #status Confirmed |> updateRecord)
    else pure (Left AppointmentNotPending)

cancelAppointment :: (?modelContext :: ModelContext) => Appointment -> IO BookingResult
cancelAppointment staleAppointment = withTransaction do
  waitForOtherBookings

  appointment <- fetch staleAppointment.id
  appointmentServices <- fetchAppointmentServices appointment

  if canBeCancelled appointment.status (map (.status) appointmentServices)
    then do
      forEach appointmentServices cancelService
      Right <$> (appointment |> set #status AppointmentStatusCancelled |> updateRecord)
    else pure (Left AppointmentAlreadyStarted)

changeServiceStatus :: (?modelContext :: ModelContext) => AppointmentService -> AppointmentServiceStatus -> IO (Either BookingError ServiceChange)
changeServiceStatus staleAppointmentService status = withTransaction do
  waitForOtherBookings

  appointmentService <- fetch staleAppointmentService.id
  appointment <- fetch appointmentService.appointmentId

  if
    | appointmentService.status == AppointmentServiceStatusCancelled -> pure (Left ServiceAlreadyCancelled)
    | status == AppointmentServiceStatusCancelled -> do
        cancelService appointmentService
        Right <$> cancelWhenNothingIsLeft appointment
    | appointment.status /= Confirmed -> pure (Left AppointmentNotConfirmed)
    | otherwise -> do
        appointmentService |> set #status status |> updateRecord
        pure (Right ServiceUpdated)

cancelWhenNothingIsLeft :: (?modelContext :: ModelContext) => Appointment -> IO ServiceChange
cancelWhenNothingIsLeft appointment = do
  appointmentServices <- fetchAppointmentServices appointment

  if all (\service -> service.status == AppointmentServiceStatusCancelled) appointmentServices
    then do
      appointment |> set #status AppointmentStatusCancelled |> updateRecord
      pure LastServiceCancelled
    else pure ServiceCancelled

cancelService :: (?modelContext :: ModelContext) => AppointmentService -> IO ()
cancelService appointmentService = do
  releaseQuantities [appointmentService]

  appointmentService
    |> set #status AppointmentServiceStatusCancelled
    |> set #holdsQuantity False
    |> updateRecord

  pure ()

takeQuantity :: (?modelContext :: ModelContext) => Id Service -> IO Bool
takeQuantity serviceId = do
  changedRows <-
    sqlExecTyped
      [typedSql|
        UPDATE services
        SET quantity = quantity - 1
        WHERE id = ${serviceId} AND quantity > 0
      |]

  pure (changedRows > 0)

releaseQuantities :: (?modelContext :: ModelContext) => [AppointmentService] -> IO ()
releaseQuantities appointmentServices =
  forEach (filter (.holdsQuantity) appointmentServices) \appointmentService -> do
    let serviceId = appointmentService.serviceId

    sqlExecTyped
      [typedSql|
        UPDATE services
        SET quantity = quantity + 1
        WHERE id = ${serviceId} AND quantity IS NOT NULL
      |]

    pure ()

fetchAppointmentServices :: (?modelContext :: ModelContext) => Appointment -> IO [AppointmentService]
fetchAppointmentServices appointment =
  query @AppointmentService
    |> filterWhere (#appointmentId, appointment.id)
    |> orderByAsc #startsAt
    |> fetch

fetchKeptServiceIds :: (?modelContext :: ModelContext) => Appointment -> IO [Id Service]
fetchKeptServiceIds appointment = do
  appointmentServices <- fetchAppointmentServices appointment

  appointmentServices
    |> filter (\service -> service.status /= AppointmentServiceStatusCancelled)
    |> map (.serviceId)
    |> pure

waitForOtherBookings :: (?modelContext :: ModelContext) => IO ()
waitForOtherBookings = do
  settings <- fetchSalonSettings
  let settingsId = settings.id

  _ <- sqlQueryTyped [typedSql| SELECT id FROM salon_settings WHERE id = ${settingsId} FOR UPDATE |]
  pure ()
