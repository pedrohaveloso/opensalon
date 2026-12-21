module Web.Form.ConflictWarning where

import Application.Booking.Conflicts
import Web.Controller.Prelude

warnAboutConflicts :: (?modelContext :: ModelContext, ?request :: Request) => IO ()
warnAboutConflicts = do
  conflictingAppointmentIds <- fetchConflictingAppointmentIds

  unless (null conflictingAppointmentIds) do
    setErrorMessage (conflictWarning (length conflictingAppointmentIds))

conflictWarning :: Int -> Text
conflictWarning 1 = "1 agendamento ficou fora dos horários de atendimento."
conflictWarning count = tshow count <> " agendamentos ficaram fora dos horários de atendimento."
