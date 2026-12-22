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

sendEmailConfirmation :: (?modelContext :: ModelContext) => User -> IO ()
sendEmailConfirmation user = do
  _ <- newRecord @EmailConfirmationJob |> set #userId user.id |> createRecord
  pure ()

sendLinkToNewEmail :: (?modelContext :: ModelContext) => User -> User -> IO ()
sendLinkToNewEmail original user =
  when (isJust user.email && user.email /= original.email) do
    if hasPassword user then sendEmailConfirmation user else sendPasswordLink FirstAccess user
