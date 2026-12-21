module Web.Controller.Admin.BusinessHours where

import Web.Controller.Prelude
import Web.Form.ConflictWarning
import Web.Form.WeeklyHours
import Web.View.Admin.BusinessHours

instance Controller AdminBusinessHoursController where
  beforeAction = requireAdmin

  action AdminEditBusinessHoursAction = do
    businessHours <- query @BusinessHour |> fetch
    render BusinessHoursView {workingDays = workingDaysFrom (map hoursFromBusinessHour businessHours), formError = Nothing}
  action AdminUpdateBusinessHoursAction = do
    let workingDays = submittedWorkingDays

    case validateWorkingDays workingDays of
      Left message -> render BusinessHoursView {workingDays, formError = Just message}
      Right workingHours -> do
        replaceBusinessHours workingHours
        setSuccessMessage "Horário de funcionamento salvo."
        warnAboutConflicts
        redirectTo AdminEditBusinessHoursAction

hoursFromBusinessHour :: BusinessHour -> WorkingHours
hoursFromBusinessHour businessHour =
  WorkingHours {weekday = businessHour.weekday, opensAt = businessHour.opensAt, closesAt = businessHour.closesAt}

replaceBusinessHours :: (?modelContext :: ModelContext) => [WorkingHours] -> IO ()
replaceBusinessHours workingHours = withTransaction do
  currentHours <- query @BusinessHour |> fetch
  deleteRecords currentHours

  forEach workingHours \hours -> do
    newRecord @BusinessHour
      |> set #weekday hours.weekday
      |> set #opensAt hours.opensAt
      |> set #closesAt hours.closesAt
      |> createRecord
    pure ()
