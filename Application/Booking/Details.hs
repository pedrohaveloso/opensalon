module Application.Booking.Details where

import Application.Booking.Rules
import Generated.Types
import IHP.ControllerPrelude

data BookedService = BookedService
  { record :: AppointmentService,
    service :: Service,
    professionalName :: Text
  }

data AppointmentDetails = AppointmentDetails
  { appointment :: Appointment,
    customer :: User,
    bookedServices :: [BookedService]
  }

fetchDetails :: (?modelContext :: ModelContext) => [Appointment] -> IO [AppointmentDetails]
fetchDetails appointments = do
  customers <- query @User |> filterWhereIn (#id, nub (map (.customerId) appointments)) |> fetch

  appointmentServices <-
    query @AppointmentService
      |> filterWhereIn (#appointmentId, map (.id) appointments)
      |> orderByAsc #startsAt
      |> fetch

  services <- query @Service |> filterWhereIn (#id, nub (map (.serviceId) appointmentServices)) |> fetch
  professionals <- fetchProfessionalProfiles

  let bookedServiceFrom appointmentService = do
        service <- find (\service -> service.id == appointmentService.serviceId) services
        profile <- find (\profile -> profile.professional.id == appointmentService.professionalId) professionals

        pure BookedService {record = appointmentService, service, professionalName = profile.user.name}

  let detailsFrom appointment = do
        customer <- find (\customer -> customer.id == appointment.customerId) customers

        let bookedServices =
              appointmentServices
                |> filter (\appointmentService -> appointmentService.appointmentId == appointment.id)
                |> sortOn (\appointmentService -> appointmentService.status == AppointmentServiceStatusCancelled)
                |> mapMaybe bookedServiceFrom

        pure AppointmentDetails {appointment, customer, bookedServices}

  pure (mapMaybe detailsFrom appointments)

fetchDetailsOf :: (?modelContext :: ModelContext) => Appointment -> IO AppointmentDetails
fetchDetailsOf appointment =
  fetchDetails [appointment]
    >>= maybe (error "Agendamento sem cliente") pure
    . head

data ProfessionalProfile = ProfessionalProfile
  { professional :: Professional,
    user :: User
  }

fetchProfessionalProfiles :: (?modelContext :: ModelContext) => IO [ProfessionalProfile]
fetchProfessionalProfiles = do
  professionals <- query @Professional |> fetch
  users <- query @User |> filterWhereIn (#id, map (.userId) professionals) |> orderByAsc #name |> fetch

  let profileFrom user = do
        professional <- find (\professional -> professional.userId == user.id) professionals
        pure ProfessionalProfile {professional, user}

  pure (mapMaybe profileFrom users)

keptServices :: AppointmentDetails -> [BookedService]
keptServices details =
  details.bookedServices
    |> filter (\bookedService -> bookedService.record.status /= AppointmentServiceStatusCancelled)

relevantServices :: AppointmentDetails -> [BookedService]
relevantServices details
  | null (keptServices details) = details.bookedServices
  | otherwise = keptServices details

totalInCents :: AppointmentDetails -> Int
totalInCents details =
  relevantServices details
    |> map (\bookedService -> bookedService.record.priceInCents)
    |> sum

progressOfDetails :: AppointmentDetails -> AppointmentProgress
progressOfDetails details =
  progressOf details.appointment.status (map (\bookedService -> bookedService.record.status) details.bookedServices)

serviceStatuses :: AppointmentDetails -> [AppointmentServiceStatus]
serviceStatuses details = map (\bookedService -> bookedService.record.status) details.bookedServices
