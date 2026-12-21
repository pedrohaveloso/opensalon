module Web.View.Admin.BusinessHours where

import Web.Form.WeeklyHours
import Web.View.Component.WeeklyHoursForm
import Web.View.Prelude

data BusinessHoursView = BusinessHoursView
  { workingDays :: [WorkingDay],
    formError :: Maybe Text
  }

instance View BusinessHoursView where
  beforeRender _ = setTitle "Funcionamento"

  html BusinessHoursView {workingDays, formError} =
    [hsx|
      {pageHeader "Horário de funcionamento" mempty}
      {errorAlert formError}
      {renderWeeklyHoursForm (pathTo AdminUpdateBusinessHoursAction) workingDays}
    |]
