module Web.Job.PasswordLink where

import Application.Account
import Application.Salon (fetchSalonSettings)
import Generated.Types
import IHP.ControllerPrelude
import IHP.Mail (sendMail)
import Web.Job.Retry
import Web.Mail.PasswordLinkMail

instance Job PasswordLinkJob where
  backoffStrategy = mailBackoff
  timeoutInMicroseconds = mailTimeoutInMicroseconds

  perform PasswordLinkJob {userId, purpose} = do
    user <- fetch userId

    when (isJust user.email) do
      settings <- fetchSalonSettings
      token <- issuePasswordToken purpose user
      sendMail PasswordLinkMail {purpose, user, token, settings}
