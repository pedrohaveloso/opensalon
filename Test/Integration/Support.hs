module Test.Integration.Support
  ( module Test.Integration.Support,
    module Config,
    module Generated.Types,
    module IHP.ControllerPrelude,
    module IHP.Hspec,
    module IHP.Test.Mocking,
    module Network.HTTP.Types.Status,
    module Test.Hspec,
    module Web.Types,
  )
where

import Application.Account (changePassword)
import Application.Booking.Rules (firstDayOfWeek)
import Application.Booking.Scheduling
import Application.Clock (currentSalonDay)
import Application.EmailConfirmation (confirmEmail)
import Config
import qualified Data.ByteString.Char8 as ByteString
import qualified Data.Text as Text
import Generated.Types
import IHP.ControllerPrelude
import IHP.Hspec
import IHP.Test.Mocking
import Network.HTTP.Types.Status
import Network.Wai (Request (rawPathInfo), Response, responseHeaders)
import Test.Hspec
import Web.FrontController ()
import Web.Job.AppointmentMail ()
import Web.Job.EmailConfirmation ()
import Web.Job.PasswordLink ()
import Web.Routes ()
import Web.Types

type Scenario = MockContext WebApplication

withTemporarySalon :: SpecWith Scenario -> Spec
withTemporarySalon = aroundAll (withIHPApp WebApplication config)

scenario :: String -> ((ContextParameters WebApplication) => IO ()) -> SpecWith Scenario
scenario description steps = it description (withContext (emptyDatabase >> steps))

emptyDatabase :: (?modelContext :: ModelContext) => IO ()
emptyDatabase = do
  deleteAll @AppointmentService
  deleteAll @Appointment
  deleteAll @Closure
  deleteAll @Professional
  deleteAll @Service
  deleteAll @BusinessHour
  deleteAll @CarouselSlide
  deleteAll @SalonSetting
  deleteAll @User

deliverQueuedMails :: (?modelContext :: ModelContext, ?request :: Request) => IO ()
deliverQueuedMails = deliverQueuedMailsWith ?request.frameworkConfig

deliverQueuedMailsWith :: (?modelContext :: ModelContext) => FrameworkConfig -> IO ()
deliverQueuedMailsWith frameworkConfig = do
  let ?context = frameworkConfig

  appointmentMails <- query @AppointmentMailJob |> filterWhere (#status, JobStatusNotStarted) |> orderByAsc #createdAt |> fetch
  forEach appointmentMails \job -> do
    perform job
    _ <- job |> set #status JobStatusSucceeded |> updateRecord
    pure ()

  passwordLinks <- query @PasswordLinkJob |> filterWhere (#status, JobStatusNotStarted) |> orderByAsc #createdAt |> fetch
  forEach passwordLinks \job -> do
    perform job
    _ <- job |> set #status JobStatusSucceeded |> updateRecord
    pure ()

  confirmations <- query @EmailConfirmationJob |> filterWhere (#status, JobStatusNotStarted) |> orderByAsc #createdAt |> fetch
  forEach confirmations \job -> do
    perform job
    _ <- job |> set #status JobStatusSucceeded |> updateRecord
    pure ()

visiting :: (?request :: Request) => ByteString -> ((?request :: Request) => result) -> result
visiting path action =
  let ?request = originalRequest {rawPathInfo = path}
   in action
  where
    originalRequest = ?request

withCookiesFrom :: (?request :: Request) => Response -> ((?request :: Request) => result) -> result
withCookiesFrom response action =
  let ?request = originalRequest {requestHeaders = ("Cookie", sessionCookie) : requestHeaders originalRequest}
   in action
  where
    originalRequest = ?request

    sessionCookie =
      responseHeaders response
        |> filter ((== "Set-Cookie") . fst)
        |> map (ByteString.takeWhile (/= ';') . snd)
        |> ByteString.intercalate "; "

locationOf :: Response -> Text
locationOf response =
  lookup "Location" (responseHeaders response)
    |> maybe "" cs
    |> Text.replace "http://localhost" ""

shouldRedirectTo :: Response -> Text -> IO ()
shouldRedirectTo response path = locationOf response `shouldBe` path

registerCustomer :: (?modelContext :: ModelContext) => Text -> IO User
registerCustomer = registerUser Customer

registerAdmin :: (?modelContext :: ModelContext) => IO User
registerAdmin = registerUser Admin "Leila"

registerUser :: (?modelContext :: ModelContext) => UserRole -> Text -> IO User
registerUser accessRole name =
  newRecord @User
    |> set #name name
    |> set #email (Just (toLower name <> "@exemplo.com"))
    |> set #phone "14991234567"
    |> set #accessRole accessRole
    |> createRecord
    >>= changePassword "senha-segura"
    >>= confirmEmail

registerService :: (?modelContext :: ModelContext) => Text -> Int -> Int -> IO Service
registerService name durationInMinutes priceInCents =
  newRecord @Service
    |> set #name name
    |> set #durationInMinutes durationInMinutes
    |> set #priceInCents priceInCents
    |> createRecord

registerProfessional :: (?modelContext :: ModelContext) => Text -> [Service] -> IO Professional
registerProfessional name services = do
  user <- registerUser Staff name
  professional <- newRecord @Professional |> set #userId user.id |> createRecord

  forEach services \service -> do
    newRecord @ProfessionalService
      |> set #professionalId professional.id
      |> set #serviceId service.id
      |> createRecord
    pure ()

  forEach [1 .. 7] \weekday -> do
    newRecord @ProfessionalSchedule
      |> set #professionalId professional.id
      |> set #weekday weekday
      |> set #opensAt (TimeOfDay 9 0 0)
      |> set #closesAt (TimeOfDay 18 0 0)
      |> createRecord
    pure ()

  pure professional

openSalonEveryDay :: (?modelContext :: ModelContext) => IO ()
openSalonEveryDay =
  forEach [1 .. 7] \weekday -> do
    newRecord @BusinessHour
      |> set #weekday weekday
      |> set #opensAt (TimeOfDay 9 0 0)
      |> set #closesAt (TimeOfDay 18 0 0)
      |> createRecord
    pure ()

mondayInTwoWeeks :: (?modelContext :: ModelContext) => IO Day
mondayInTwoWeeks = addDays 14 . firstDayOfWeek <$> currentSalonDay

atHour :: Day -> Int -> LocalTime
atHour day hour = LocalTime day (TimeOfDay hour 0 0)

requestFor :: User -> [Service] -> LocalTime -> BookingRequest
requestFor customer services startsAt =
  BookingRequest
    { customerId = customer.id,
      choices = map (\service -> ServiceChoice {serviceId = service.id, preferredProfessionalId = Nothing}) services,
      startsAt,
      notes = ""
    }

book :: (?modelContext :: ModelContext) => AppointmentStatus -> User -> [Service] -> LocalTime -> IO Appointment
book status customer services startsAt =
  bookAppointment status (requestFor customer services startsAt)
    >>= either (\bookingError -> error ("Agendamento recusado: " <> tshow bookingError)) pure

createAppointmentOn :: (?modelContext :: ModelContext) => User -> Service -> Professional -> AppointmentServiceStatus -> LocalTime -> IO Appointment
createAppointmentOn customer service professional status startsAt = do
  appointment <-
    newRecord @Appointment
      |> set #customerId customer.id
      |> set #status Confirmed
      |> set #startsAt startsAt
      |> createRecord

  newRecord @AppointmentService
    |> set #appointmentId appointment.id
    |> set #serviceId service.id
    |> set #professionalId professional.id
    |> set #status status
    |> set #startsAt startsAt
    |> set #endsAt (addLocalTime (fromIntegral (service.durationInMinutes * 60)) startsAt)
    |> set #priceInCents service.priceInCents
    |> createRecord

  pure appointment

servicesOf :: (?modelContext :: ModelContext) => Appointment -> IO [AppointmentService]
servicesOf = fetchAppointmentServices

bookingParams :: [Service] -> LocalTime -> [(ByteString, ByteString)]
bookingParams services startsAt =
  map (\service -> ("serviceIds", idToParam service.id)) services
    <> [ ("day", cs (tshow startsAt.localDay)),
         ("startsAt", cs (tshow startsAt.localDay <> "T" <> tshow startsAt.localTimeOfDay))
       ]
