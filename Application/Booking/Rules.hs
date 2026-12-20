module Application.Booking.Rules where

import Generated.Types
import IHP.Prelude

data AppointmentProgress
  = AwaitingConfirmation
  | Scheduled
  | InService
  | Finished
  | Missed
  | Cancelled
  deriving (Eq, Show, Enum, Bounded)

isWithinChangeDeadline :: Int -> Day -> Day -> Bool
isWithinChangeDeadline deadlineInDays today appointmentDay =
  diffDays appointmentDay today >= fromIntegral deadlineInDays

lastDayToChange :: Int -> Day -> Day
lastDayToChange deadlineInDays = addDays (negate (fromIntegral deadlineInDays))

firstDayOfWeek :: Day -> Day
firstDayOfWeek day =
  addDays (negate (fromIntegral (dayOfWeekDiff (dayOfWeek day) Monday))) day

suggestSameWeekDay :: Day -> Day -> [Day] -> Maybe Day
suggestSameWeekDay today requestedDay appointmentDays =
  appointmentDays
    |> filter (\day -> day >= today && firstDayOfWeek day == firstDayOfWeek requestedDay)
    |> sort
    |> head
    |> \case
      Just firstDay | firstDay /= requestedDay -> Just firstDay
      _ -> Nothing

isBookable :: Service -> Bool
isBookable service = service.status == Active && not (isSoldOut service)

isSoldOut :: Service -> Bool
isSoldOut service = maybe False (<= 0) service.quantity

isOpen :: AppointmentServiceStatus -> Bool
isOpen status = status `elem` [AppointmentServiceStatusPending, InProgress]

canBeRescheduled :: AppointmentStatus -> [AppointmentServiceStatus] -> Bool
canBeRescheduled status serviceStatuses =
  status
    /= AppointmentStatusCancelled
    && all (`elem` [AppointmentServiceStatusPending, AppointmentServiceStatusCancelled]) serviceStatuses

canBeCancelled :: AppointmentStatus -> [AppointmentServiceStatus] -> Bool
canBeCancelled status serviceStatuses =
  status /= AppointmentStatusCancelled && all (`notElem` [InProgress, Completed]) serviceStatuses

progressOf :: AppointmentStatus -> [AppointmentServiceStatus] -> AppointmentProgress
progressOf AppointmentStatusCancelled _ = Cancelled
progressOf AppointmentStatusPending _ = AwaitingConfirmation
progressOf Confirmed serviceStatuses
  | InProgress `elem` serviceStatuses = InService
  | hasOpenService && Completed `elem` serviceStatuses = InService
  | hasOpenService = Scheduled
  | Completed `elem` serviceStatuses = Finished
  | NoShow `elem` serviceStatuses = Missed
  | otherwise = Cancelled
  where
    hasOpenService = any isOpen serviceStatuses
