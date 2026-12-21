module Web.Mail.Delivery where

import Application.Account (hasPassword)
import Generated.Types
import IHP.ControllerPrelude

notifyCustomer :: (?modelContext :: ModelContext) => AppointmentNotice -> Appointment -> IO ()
notifyCustomer notice appointment = do
  _ <-
    newRecord @AppointmentMailJob
      |> set #appointmentId appointment.id
      |> set #notice notice
      |> createRecord
  pure ()

sendPasswordLink :: (?modelContext :: ModelContext) => PasswordLinkPurpose -> User -> IO ()
sendPasswordLink purpose user =
  when (isJust user.email) do
    _ <-
      newRecord @PasswordLinkJob
        |> set #userId user.id
        |> set #purpose purpose
        |> createRecord
    pure ()

sendLinkToNewEmail :: (?modelContext :: ModelContext) => User -> User -> IO ()
sendLinkToNewEmail original user =
  when (user.email /= original.email && not (hasPassword user)) (sendPasswordLink FirstAccess user)
