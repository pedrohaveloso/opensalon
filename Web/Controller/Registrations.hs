module Web.Controller.Registrations where

import Application.Account
import Web.Controller.Prelude
import Web.Mail.Delivery
import Web.View.Registrations.New

instance Controller RegistrationsController where
  action NewRegistrationAction = case currentUserOrNothing of
    Just user -> redirectToPath (homePathOf user)
    Nothing -> render NewView {user = newRecord}
  action CreateRegistrationAction = do
    let password = param @Text "password"

    newRecord @User
      |> fillContact
      |> requireEmail
      |> set #passwordHash (Just password)
      |> validateField #passwordHash (validateMaybe isStrongPassword)
      |> validateEmailIsUnused
      >>= ifValid \case
        Left user -> render NewView {user}
        Right user -> do
          user <- user |> set #passwordHash Nothing |> createRecord >>= changePassword password
          startSession user
          sendEmailConfirmation user
          setSuccessMessage "Conta criada."
          redirectToPathSeeOther (homePathOf user)
