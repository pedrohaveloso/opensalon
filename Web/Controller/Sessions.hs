module Web.Controller.Sessions where

import Application.Account
import qualified IHP.AuthSupport.Lockable as Lockable
import Web.Controller.Prelude
import Web.View.Sessions.New

maximumFailedAttempts :: Int
maximumFailedAttempts = 10

instance Controller SessionsController where
  action NewSessionAction = case currentUserOrNothing of
    Just user -> redirectToPath (homePathOf user)
    Nothing -> render NewView {email = ""}
  action CreateSessionAction = do
    let email = normalizeEmail (param "email")
    let password = param @Text "password"

    user <- query @User |> filterWhere (#email, Just email) |> fetchOneOrNothing
    isLocked <- maybe (pure False) Lockable.isLocked user

    let refuse message = do
          setErrorMessage message
          render NewView {email}

    case user of
      _ | isLocked -> refuse "Muitas tentativas erradas. Tente de novo em 1 hora ou redefina sua senha."
      Just user | verifyPassword user password -> do
        user <- user |> set #failedLoginAttempts 0 |> set #lockedAt Nothing |> updateRecord
        startSession user
        pageAfterLogin user >>= redirectToPathSeeOther
      Just user -> do
        registerFailedAttempt user
        refuse invalidCredentialsMessage
      Nothing -> refuse invalidCredentialsMessage
  action DeleteSessionAction = do
    forEach (currentUserOrNothing @User) logout
    redirectToPathSeeOther "/"
  action EndAllSessionsAction = do
    requireLogin
    endAllSessions currentUser
    logout (currentUser @User)
    setSuccessMessage "Você saiu de todos os dispositivos."
    redirectToPathSeeOther (pathTo NewSessionAction)

invalidCredentialsMessage :: Text
invalidCredentialsMessage = "E-mail ou senha incorretos."

registerFailedAttempt :: (?modelContext :: ModelContext) => User -> IO ()
registerFailedAttempt user = do
  user <- user |> incrementField #failedLoginAttempts |> updateRecord

  when (user.failedLoginAttempts >= maximumFailedAttempts) do
    _ <- Lockable.lock user
    pure ()
