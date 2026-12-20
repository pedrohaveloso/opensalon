module Application.Booking.Availability where

import Generated.Types
import IHP.ModelSupport
import IHP.Prelude

data TimeSpan = TimeSpan
  { startsAt :: LocalTime,
    endsAt :: LocalTime
  }
  deriving (Eq, Show)

data ProfessionalAgenda = ProfessionalAgenda
  { professionalId :: Id Professional,
    offeredServiceIds :: [Id Service],
    workingHours :: Maybe TimeSpan,
    closedSpans :: [TimeSpan],
    bookedSpans :: [TimeSpan]
  }
  deriving (Eq, Show)

data RequestedService = RequestedService
  { serviceId :: Id Service,
    durationInMinutes :: Int,
    preferredProfessionalId :: Maybe (Id Professional)
  }
  deriving (Eq, Show)

data Assignment = Assignment
  { serviceId :: Id Service,
    professionalId :: Id Professional,
    timeSpan :: TimeSpan
  }
  deriving (Eq, Show)

minutesBetweenStarts :: Int
minutesBetweenStarts = 30

availableStarts :: [ProfessionalAgenda] -> [RequestedService] -> LocalTime -> [LocalTime]
availableStarts _ [] _ = []
availableStarts agendas requestedServices earliestStart =
  agendas
    |> concatMap candidateStarts
    |> filter (>= earliestStart)
    |> nub
    |> sort
    |> filter (isJust . assignProfessionals agendas requestedServices)

candidateStarts :: ProfessionalAgenda -> [LocalTime]
candidateStarts ProfessionalAgenda {workingHours = Nothing} = []
candidateStarts ProfessionalAgenda {workingHours = Just hours, closedSpans, bookedSpans} =
  regularStarts <> startsAfterBusySpans
  where
    regularStarts =
      hours.startsAt
        |> iterate (addMinutes minutesBetweenStarts)
        |> takeWhile (< hours.endsAt)

    startsAfterBusySpans =
      (closedSpans <> bookedSpans)
        |> map (.endsAt)
        |> filter (\moment -> moment > hours.startsAt && moment < hours.endsAt)

assignProfessionals :: [ProfessionalAgenda] -> [RequestedService] -> LocalTime -> Maybe [Assignment]
assignProfessionals agendas = assignNext Nothing
  where
    assignNext _ [] _ = Just []
    assignNext previousProfessionalId (requestedService : remainingServices) startsAt = do
      let timeSpan = timeSpanFrom startsAt requestedService.durationInMinutes

      agenda <-
        agendas
          |> filter (canPerform requestedService timeSpan)
          |> sortOn (\agenda -> (Just agenda.professionalId /= previousProfessionalId, length agenda.bookedSpans))
          |> head

      followingAssignments <- assignNext (Just agenda.professionalId) remainingServices timeSpan.endsAt

      let assignment =
            Assignment
              { serviceId = requestedService.serviceId,
                professionalId = agenda.professionalId,
                timeSpan
              }

      pure (assignment : followingAssignments)

canPerform :: RequestedService -> TimeSpan -> ProfessionalAgenda -> Bool
canPerform requestedService timeSpan agenda =
  isAcceptedProfessional
    && requestedService.serviceId
    `elem` agenda.offeredServiceIds
    && isWorkingDuring timeSpan agenda
    && not (any (overlaps timeSpan) agenda.bookedSpans)
  where
    isAcceptedProfessional =
      requestedService.preferredProfessionalId
        |> maybe True (== agenda.professionalId)

isWorkingDuring :: TimeSpan -> ProfessionalAgenda -> Bool
isWorkingDuring timeSpan agenda =
  isInsideWorkingHours && not (any (overlaps timeSpan) agenda.closedSpans)
  where
    isInsideWorkingHours =
      agenda.workingHours
        |> maybe False (\hours -> timeSpan.startsAt >= hours.startsAt && timeSpan.endsAt <= hours.endsAt)

overlaps :: TimeSpan -> TimeSpan -> Bool
overlaps first second =
  first.startsAt < second.endsAt && second.startsAt < first.endsAt

sharedHours :: Day -> (TimeOfDay, TimeOfDay) -> (TimeOfDay, TimeOfDay) -> Maybe TimeSpan
sharedHours day (firstOpening, firstClosing) (secondOpening, secondClosing)
  | opening < closing = Just TimeSpan {startsAt = LocalTime day opening, endsAt = LocalTime day closing}
  | otherwise = Nothing
  where
    opening = max firstOpening secondOpening
    closing = min firstClosing secondClosing

timeSpanFrom :: LocalTime -> Int -> TimeSpan
timeSpanFrom startsAt durationInMinutes =
  TimeSpan {startsAt, endsAt = addMinutes durationInMinutes startsAt}

wholeDay :: Day -> TimeSpan
wholeDay day =
  TimeSpan {startsAt = LocalTime day midnight, endsAt = LocalTime (addDays 1 day) midnight}

addMinutes :: Int -> LocalTime -> LocalTime
addMinutes minutes = addLocalTime (fromIntegral (minutes * 60))
