module Web.Controller.Profile where

import Application.Account
import Application.EmailConfirmation
import qualified Data.Text as Text
import Web.Controller.Prelude
import Web.Mail.Delivery
import Web.View.Profile.Edit

instance Controller ProfileController where
  beforeAction = requireLogin

  action EditProfileAction = render EditView {user = currentUser}
  action UpdateProfileAction = do
    let password = paramOrDefault @Text "" "password"
    let wantsNewPassword = not (Text.null password)
    let validatePassword user
          | wantsNewPassword = user |> set #passwordHash (Just password) |> validateField #passwordHash (validateMaybe isStrongPassword)
          | otherwise = user

    currentUser
      |> fillContact
      |> requireEmail
      |> validatePassword
      |> validateEmailIsUnused
      >>= ifValid \case
        Left user -> render EditView {user}
        Right user -> do
          user <- user |> set #passwordHash currentUser.passwordHash |> discardLinksOfOldEmail currentUser |> updateRecord
          sendLinkToNewEmail currentUser user
          when wantsNewPassword (changePassword password user >>= startSession)

          setSuccessMessage "Seus dados foram salvos."
          redirectTo EditProfileAction
