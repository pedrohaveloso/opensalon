module Web.Controller.EmailConfirmations where

import Application.EmailConfirmation
import Web.Controller.Prelude
import Web.Mail.Delivery

instance Controller EmailConfirmationsController where
  action ResendEmailConfirmationAction = do
    requireLogin
    hasRecentMail <- hasRecentConfirmationMail currentUser

    if
      | hasConfirmedEmail currentUser -> setSuccessMessage "Seu e-mail já está confirmado."
      | hasRecentMail -> setErrorMessage "Espere um minuto para pedir outro link."
      | otherwise -> do
          sendEmailConfirmation currentUser
          setSuccessMessage "Enviamos um novo link para o seu e-mail."

    redirectBackWithFallback (homePathOf currentUser)
  action ConfirmEmailAction {token} =
    fetchUserByConfirmationToken token >>= \case
      Just user -> do
        _ <- confirmEmail user
        setSuccessMessage "E-mail confirmado."
        redirectToPath (pageAfterConfirmation user)
      Nothing -> do
        setErrorMessage "Esse link não vale mais. Entre na sua conta para pedir outro."
        redirectToPath (maybe (pathTo NewSessionAction) homePathOf (currentUserOrNothing @User))

pageAfterConfirmation :: (?request :: Request) => User -> Text
pageAfterConfirmation user
  | ((.id) <$> currentUserOrNothing @User) /= Just user.id = pathTo NewSessionAction
  | user.accessRole == Customer = pathTo NewAppointmentAction
  | otherwise = homePathOf user
