module Web.Form.WeeklyHours where

import Data.Traversable (traverse)
import Web.Controller.Prelude

data WorkingDay = WorkingDay
  { weekday :: Int,
    isOpen :: Bool,
    opensAt :: Text,
    closesAt :: Text
  }
  deriving (Eq, Show)

data WorkingHours = WorkingHours
  { weekday :: Int,
    opensAt :: TimeOfDay,
    closesAt :: TimeOfDay
  }
  deriving (Eq, Show)

weekdays :: [Int]
weekdays = [1 .. 7]

workingDaysFrom :: [WorkingHours] -> [WorkingDay]
workingDaysFrom hours = map workingDayOf weekdays
  where
    workingDayOf weekday =
      hours
        |> find (\hours -> hours.weekday == weekday)
        |> maybe
          WorkingDay {weekday, isOpen = False, opensAt = "09:00", closesAt = "18:00"}
          (\hours -> WorkingDay {weekday, isOpen = True, opensAt = formatTimeOfDay hours.opensAt, closesAt = formatTimeOfDay hours.closesAt})

submittedWorkingDays :: (?request :: Request) => [WorkingDay]
submittedWorkingDays = map submittedWorkingDay weekdays
  where
    submittedWorkingDay weekday =
      WorkingDay
        { weekday,
          isOpen = hasParam ("isOpen-" <> cs (tshow weekday)),
          opensAt = paramOrDefault "" ("opensAt-" <> cs (tshow weekday)),
          closesAt = paramOrDefault "" ("closesAt-" <> cs (tshow weekday))
        }

validateWorkingDays :: [WorkingDay] -> Either Text [WorkingHours]
validateWorkingDays workingDays =
  workingDays
    |> filter (.isOpen)
    |> traverse validateWorkingDay

validateWorkingDay :: WorkingDay -> Either Text WorkingHours
validateWorkingDay workingDay =
  case (parseTimeOfDay workingDay.opensAt, parseTimeOfDay workingDay.closesAt) of
    (Just opensAt, Just closesAt) | opensAt < closesAt -> Right WorkingHours {weekday = workingDay.weekday, opensAt, closesAt}
    _ -> Left ("Confira os horários de " <> weekdayName (toEnum workingDay.weekday) <> ": o fim precisa ser depois do início.")
