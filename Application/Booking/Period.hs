module Application.Booking.Period where

import Generated.Types
import IHP.ControllerPrelude

data Period = Period
  { firstDay :: Maybe Day,
    lastDay :: Maybe Day
  }
  deriving (Eq, Show)

startingWithin :: Period -> QueryBuilder "appointments" -> QueryBuilder "appointments"
startingWithin period appointments =
  appointments
    |> startingFrom period.firstDay
    |> startingUntil period.lastDay

startingFrom :: Maybe Day -> QueryBuilder "appointments" -> QueryBuilder "appointments"
startingFrom Nothing appointments = appointments
startingFrom (Just day) appointments =
  appointments |> filterWhereGreaterThanOrEqualTo (#startsAt, LocalTime day midnight)

startingUntil :: Maybe Day -> QueryBuilder "appointments" -> QueryBuilder "appointments"
startingUntil Nothing appointments = appointments
startingUntil (Just day) appointments =
  appointments |> filterWhereLessThan (#startsAt, LocalTime (addDays 1 day) midnight)
