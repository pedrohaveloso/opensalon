module Web.Job.EmailConfirmation where

import Application.EmailConfirmation
import Application.Salon (fetchSalonSettings)
import Generated.Types
import IHP.ControllerPrelude
import IHP.Mail (sendMail)
import Web.Job.Retry
import Web.Mail.EmailConfirmationMail

instance Job EmailConfirmationJob where
  backoffStrategy = mailBackoff
  timeoutInMicroseconds = mailTimeoutInMicroseconds

  perform EmailConfirmationJob {userId} = do
    user <- fetch userId

    when (isJust user.email && not (hasConfirmedEmail user)) do
      settings <- fetchSalonSettings
      token <- issueConfirmationToken user
      sendMail EmailConfirmationMail {user, token, settings}
