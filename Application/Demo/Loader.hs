module Application.Demo.Loader where

import Application.Account
import Application.Booking.Availability
import Application.Clock
import Application.Demo.Data
import Application.EmailConfirmation
import Application.Salon (fetchSalonSettings)
import Generated.Types
import IHP.ControllerPrelude

salonHasData :: (?modelContext :: ModelContext) => IO Bool
salonHasData = do
  hasServices <- query @Service |> fetchExists
  hasProfessionals <- query @Professional |> fetchExists
  hasAppointments <- query @Appointment |> fetchExists

  pure (hasServices || hasProfessionals || hasAppointments)

loadDemoData :: (?modelContext :: ModelContext, ?context :: context, ConfigProvider context) => Text -> IO ()
loadDemoData password = do
  today <- currentSalonDay

  loadSettings
  loadBusinessHours
  services <- forM demoServices loadService
  professionals <- forM demoProfessionals (loadProfessional password services)
  customers <- forM demoCustomers (loadPerson password Customer)
  forEach demoAppointments (loadAppointment today services professionals customers)

loadSettings :: (?modelContext :: ModelContext, ?context :: context, ConfigProvider context) => IO ()
loadSettings = do
  settings <- fetchSalonSettings
  faviconUrl <- storeDemoImage "salon_settings" "favicon.png"

  settings
    |> set #salonName demoSalonName
    |> set #headline demoHeadline
    |> set #description demoDescription
    |> set #phone demoPhone
    |> set #address demoAddress
    |> set #faviconUrl (Just faviconUrl)
    |> updateRecord

  forEach demoSlides \slide -> do
    imageUrl <- storeDemoImage "carousel_slides" (slide.photo <> ".jpg")

    newRecord @CarouselSlide
      |> set #imageUrl imageUrl
      |> set #description slide.description
      |> createRecord
    pure ()

storeDemoImage :: (?context :: context, ConfigProvider context) => Text -> Text -> IO Text
storeDemoImage directory fileName = do
  storedFile <- storeFileFromPath ("static/demo/" <> fileName) def {directory}
  pure storedFile.url

loadBusinessHours :: (?modelContext :: ModelContext) => IO ()
loadBusinessHours =
  forEach demoOpenWeekdays \weekday -> do
    newRecord @BusinessHour
      |> set #weekday weekday
      |> set #opensAt demoOpeningTime
      |> set #closesAt demoClosingTime
      |> createRecord
    pure ()

loadService :: (?modelContext :: ModelContext, ?context :: context, ConfigProvider context) => DemoService -> IO Service
loadService demoService = do
  service <-
    newRecord @Service
      |> set #name demoService.name
      |> set #description demoService.description
      |> set #priceInCents demoService.priceInCents
      |> set #durationInMinutes demoService.durationInMinutes
      |> set #status demoService.status
      |> set #quantity demoService.quantity
      |> createRecord

  forEach demoService.photo \photo -> do
    imageUrl <- storeDemoImage "service_images" (photo <> ".jpg")

    newRecord @ServiceImage
      |> set #serviceId service.id
      |> set #imageUrl imageUrl
      |> createRecord
    pure ()

  pure service

loadPerson :: (?modelContext :: ModelContext) => Text -> UserRole -> DemoPerson -> IO User
loadPerson password accessRole person = do
  user <-
    newRecord @User
      |> set #name person.name
      |> set #email person.email
      |> set #phone person.phone
      |> set #accessRole accessRole
      |> createRecord

  if isJust person.email then changePassword password user >>= confirmEmail else pure user

loadProfessional :: (?modelContext :: ModelContext) => Text -> [Service] -> DemoProfessional -> IO (Text, Professional)
loadProfessional password services demoProfessional = do
  user <- loadPerson password demoProfessional.accessRole demoProfessional.person
  professional <- newRecord @Professional |> set #userId user.id |> createRecord

  forEach (servicesNamed services demoProfessional.serviceNames) \service -> do
    newRecord @ProfessionalService
      |> set #professionalId professional.id
      |> set #serviceId service.id
      |> createRecord
    pure ()

  forEach demoOpenWeekdays \weekday -> do
    newRecord @ProfessionalSchedule
      |> set #professionalId professional.id
      |> set #weekday weekday
      |> set #opensAt demoOpeningTime
      |> set #closesAt demoClosingTime
      |> createRecord
    pure ()

  pure (user.name, professional)

loadAppointment :: (?modelContext :: ModelContext) => Day -> [Service] -> [(Text, Professional)] -> [User] -> DemoAppointment -> IO ()
loadAppointment today services professionals customers demoAppointment =
  case (findCustomer, lookup demoAppointment.professionalName professionals) of
    (Just customer, Just professional) -> do
      appointment <-
        newRecord @Appointment
          |> set #customerId customer.id
          |> set #status demoAppointment.status
          |> set #startsAt firstStart
          |> set #notes demoAppointment.notes
          |> createRecord

      forEach (zip chosenServices serviceStarts) \(service, startsAt) -> do
        newRecord @AppointmentService
          |> set #appointmentId appointment.id
          |> set #serviceId service.id
          |> set #professionalId professional.id
          |> set #status demoAppointment.serviceStatus
          |> set #startsAt startsAt
          |> set #endsAt (addMinutes service.durationInMinutes startsAt)
          |> set #priceInCents service.priceInCents
          |> createRecord
        pure ()
    _ -> error ("Dados de demonstração incompletos para " <> demoAppointment.customerName)
  where
    findCustomer = find (\customer -> customer.name == demoAppointment.customerName) customers
    chosenServices = servicesNamed services demoAppointment.serviceNames
    firstStart = LocalTime (workingDay today demoAppointment.workingDaysFromToday) demoAppointment.startsAt
    serviceStarts = scanl (\startsAt service -> addMinutes service.durationInMinutes startsAt) firstStart chosenServices

servicesNamed :: [Service] -> [Text] -> [Service]
servicesNamed services = mapMaybe (\name -> find (\service -> service.name == name) services)

workingDay :: Day -> Int -> Day
workingDay today offset
  | offset < 0 = openDaysFrom (-1) !! (abs offset - 1)
  | otherwise = openDaysFrom 1 !! max 0 (offset - 1)
  where
    openDaysFrom step =
      iterate (addDays step) (addDays step today)
        |> filter (\day -> fromEnum (dayOfWeek day) `elem` demoOpenWeekdays)
