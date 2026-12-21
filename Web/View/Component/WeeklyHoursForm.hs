module Web.View.Component.WeeklyHoursForm where

import Web.Form.WeeklyHours
import Web.View.Prelude

renderWeeklyHoursForm :: Text -> [WorkingDay] -> Html
renderWeeklyHoursForm path workingDays =
  [hsx|
    <form method="POST" action={path} class="panel">
      <ul class="divide-y divide-base-300">{forEach workingDays renderWorkingDay}</ul>
      <button type="submit" class="btn btn-primary mt-5">Salvar horários</button>
    </form>
  |]

renderWorkingDay :: WorkingDay -> Html
renderWorkingDay workingDay =
  [hsx|
    <li class="flex flex-wrap items-center gap-3 py-3">
      <label class="flex min-h-11 w-full items-center sm:w-44 gap-3">
        <input type="checkbox" name={"isOpen-" <> suffix} checked={workingDay.isOpen} class="checkbox checkbox-primary"/>
        {dayName}
      </label>

      <input type="time" name={"opensAt-" <> suffix} value={workingDay.opensAt} class="input w-28" aria-label={"Início, " <> dayName}/>
      <span>às</span>
      <input type="time" name={"closesAt-" <> suffix} value={workingDay.closesAt} class="input w-28" aria-label={"Fim, " <> dayName}/>
    </li>
  |]
  where
    suffix = tshow workingDay.weekday
    dayName = capitalize (weekdayName (toEnum workingDay.weekday))
