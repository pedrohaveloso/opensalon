module Web.Controller.PasswordResets where

import Application.Account
import Application.EmailConfirmation
import Web.Controller.Prelude
import Web.Mail.Delivery
import Web.View.PasswordResets.Edit
import Web.View.PasswordResets.New

instance Controller PasswordResetsController where
  action NewPasswordResetAction = render NewView
  action CreatePasswordResetAction = do
    let email = normalizeEmail (param "email")
    user <- query @User |> filterWhere (#email, Just email) |> fetchOneOrNothing

    forEach user (sendPasswordLink ForgottenPassword)

    setSuccessMessage "Se esse e-mail estiver cadastrado, você vai receber um link para criar uma nova senha."
    redirectTo NewSessionAction
  action EditPasswordResetAction {token} = do
    _ <- requireUserByToken token
    render EditView {token, passwordError = Nothing}
  action UpdatePasswordResetAction {token} = do
    user <- requireUserByToken token
    let password = param @Text "password"

    case isStrongPassword password of
      Success -> do
        user <- changePassword password user >>= confirmEmail
        startSession user
        setSuccessMessage "Senha criada."
        redirectToPathSeeOther (homePathOf user)
      Failure message -> render EditView {token, passwordError = Just message}
      FailureHtml message -> render EditView {token, passwordError = Just message}

requireUserByToken :: (?modelContext :: ModelContext, ?request :: Request, ?respond :: Respond) => Text -> IO User
requireUserByToken token =
  fetchUserByPasswordToken token >>= \case
    Just user -> pure user
    Nothing -> do
      setErrorMessage "Esse link expirou ou já foi usado. Peça um novo."
      earlyReturn (redirectTo NewPasswordResetAction)
