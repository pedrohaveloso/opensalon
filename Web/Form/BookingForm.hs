module Web.Form.BookingForm where

import Application.Booking.Details
import Application.Booking.Rules
import Application.Booking.Scheduling
import Application.Clock
import qualified Data.Text as Text
import Data.Traversable (traverse)
import Web.Controller.Prelude
import Web.Form.CustomerPicker

data BookingForm = BookingForm
  { submitPath :: Text,
    editedDetails :: Maybe AppointmentDetails,
    customerPicker :: Maybe CustomerPicker,
    customerId :: Maybe (Id User),
    services :: [Service],
    professionalsByService :: [(Id Service, [ProfessionalProfile])],
    choices :: [ServiceChoice],
    today :: Day,
    day :: Maybe Day,
    starts :: [LocalTime],
    chosenStart :: Maybe LocalTime,
    suggestedDay :: Maybe Day,
    notes :: Text
  }

data Submission
  = Incomplete Text
  | SuggestSameWeek
  | Ready BookingRequest

loadBookingForm :: (?modelContext :: ModelContext, ?request :: Request) => Text -> Maybe Appointment -> Maybe CustomerPicker -> Maybe (Id User) -> IO BookingForm
loadBookingForm submitPath editedAppointment customerPicker customerId = do
  today <- currentSalonDay
  editedDetails <- traverse fetchDetailsOf editedAppointment

  let isFirstVisit = not (hasParam "day")
  let choices = if isFirstVisit && isJust editedDetails then maybe [] choicesFromDetails editedDetails else submittedChoices
  let keptServiceIds = maybe [] (map (.serviceId) . choicesFromDetails) editedDetails
  let day = case editedAppointment of
        Just appointment | isFirstVisit -> Just appointment.startsAt.localDay
        _ -> parseDate (paramOrDefault "" "day")

  services <- fetchChoosableServices keptServiceIds
  professionalsByService <- fetchProfessionalsByService services

  let validChoices = filter (\choice -> choice.serviceId `elem` map (.id) services) choices
  let editedAppointmentId = (.id) <$> editedAppointment

  starts <- case day of
    Just day | not (null validChoices) -> fetchAvailableStarts day validChoices editedAppointmentId
    _ -> pure []

  suggestedDay <- case (customerId, day) of
    (Just customerId, Just day) -> fetchSameWeekSuggestion customerId day editedAppointmentId
    _ -> pure Nothing

  let chosenStart = parseDateTime (paramOrDefault "" "startsAt") <|> ((.startsAt) <$> editedAppointment)
  let notes = paramOrDefault (maybe "" (.notes) editedAppointment) "notes"

  pure
    BookingForm
      { submitPath,
        editedDetails,
        customerPicker,
        customerId,
        services,
        professionalsByService,
        choices = validChoices,
        today,
        day,
        starts,
        chosenStart,
        suggestedDay,
        notes
      }

readSubmission :: (?request :: Request) => BookingForm -> Submission
readSubmission form
  | isNothing form.customerId = Incomplete "Escolha o cliente."
  | null form.choices = Incomplete "Escolha pelo menos um serviço."
  | isNothing form.day = Incomplete "Escolha o dia."
  | Text.length form.notes > maximumNotesLength = Incomplete ("Observações: use no máximo " <> tshow maximumNotesLength <> " caracteres.")
  | hasUnseenSuggestion = SuggestSameWeek
  | otherwise = maybe (Incomplete "Escolha um horário.") Ready bookingRequest
  where
    bookingRequest = do
      customerId <- form.customerId
      startsAt <- submittedStart
      pure BookingRequest {customerId, choices = form.choices, startsAt, notes = form.notes}

    submittedStart = do
      start <- parseDateTime (paramOrDefault "" "startsAt")
      if Just start.localDay == form.day then Just start else Nothing

    seenSuggestion = parseDate (paramOrDefault "" "seenSuggestion")
    hasUnseenSuggestion = isJust form.suggestedDay && form.suggestedDay /= seenSuggestion

suggestionMessage :: Text
suggestionMessage = "Veja a sugestão de dia antes de concluir."

submitBooking :: (?request :: Request) => (Text -> IO ResponseReceived) -> BookingForm -> (BookingRequest -> IO ResponseReceived) -> IO ResponseReceived
submitBooking refuse form save = case readSubmission form of
  Incomplete message -> refuse message
  SuggestSameWeek -> refuse suggestionMessage
  Ready request -> save request

choicesFromDetails :: AppointmentDetails -> [ServiceChoice]
choicesFromDetails details =
  keptServices details
    |> map
      ( \bookedService ->
          ServiceChoice
            { serviceId = bookedService.record.serviceId,
              preferredProfessionalId = Just bookedService.record.professionalId
            }
      )

submittedChoices :: (?request :: Request) => [ServiceChoice]
submittedChoices =
  paramList @Text "serviceIds"
    |> mapMaybe idFromText
    |> nub
    |> map
      ( \serviceId ->
          ServiceChoice {serviceId, preferredProfessionalId = submittedId ("professional-" <> cs (tshow serviceId))}
      )

fetchChoosableServices :: (?modelContext :: ModelContext) => [Id Service] -> IO [Service]
fetchChoosableServices keptServiceIds = do
  services <- query @Service |> orderByAsc #name |> fetch
  pure (filter (\service -> isBookable service || service.id `elem` keptServiceIds) services)

fetchProfessionalsByService :: (?modelContext :: ModelContext) => [Service] -> IO [(Id Service, [ProfessionalProfile])]
fetchProfessionalsByService services = do
  profiles <- fetchProfessionalProfiles
  professionalServices <- query @ProfessionalService |> fetch

  let offers service profile =
        profile.professional.isActive
          && any (\offer -> offer.serviceId == service.id && offer.professionalId == profile.professional.id) professionalServices

  pure (map (\service -> (service.id, filter (offers service) profiles)) services)
