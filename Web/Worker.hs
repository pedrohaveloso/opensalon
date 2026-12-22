module Web.Worker where

import Generated.Types
import IHP.Job.Runner (worker)
import IHP.Job.Types (Worker (..))
import Web.Job.AppointmentMail ()
import Web.Job.EmailConfirmation ()
import Web.Job.PasswordLink ()
import Web.Types

instance Worker WebApplication where
  workers _ =
    [ worker @AppointmentMailJob,
      worker @PasswordLinkJob,
      worker @EmailConfirmationJob
    ]
