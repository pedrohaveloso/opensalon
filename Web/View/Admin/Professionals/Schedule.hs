module Web.View.Admin.Professionals.Schedule where

import Web.Form.WeeklyHours
import Web.View.Component.WeeklyHoursForm
import Web.View.Prelude

data ScheduleView = ScheduleView
  { professional :: Professional,
    user :: User,
    workingDays :: [WorkingDay],
    formError :: Maybe Text
  }

instance View ScheduleView where
  beforeRender _ = setTitle "Horários de trabalho"

  html ScheduleView {professional, user, workingDays, formError} =
    [hsx|
      {backLink (pathTo AdminProfessionalsAction) "Profissionais"}
      {pageHeader ("Horários de " <> user.name) mempty}
      {errorAlert formError}
      {renderWeeklyHoursForm (pathTo (AdminUpdateProfessionalScheduleAction professional.id)) workingDays}
    |]
