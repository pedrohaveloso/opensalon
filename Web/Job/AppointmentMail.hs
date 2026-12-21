module Web.Job.AppointmentMail where

import Application.Booking.Details
import Application.Salon (fetchSalonSettings)
import Generated.Types
import IHP.ControllerPrelude
import IHP.Mail (sendMail)
import Web.Job.Retry
import Web.Mail.AppointmentMail

instance Job AppointmentMailJob where
  backoffStrategy = mailBackoff
  timeoutInMicroseconds = mailTimeoutInMicroseconds

  perform AppointmentMailJob {appointmentId, notice} = do
    details <- fetch appointmentId >>= fetchDetailsOf
    settings <- fetchSalonSettings

    when (isJust details.customer.email && stillApplies notice details.appointment) do
      sendMail AppointmentMail {notice, details, settings}

stillApplies :: AppointmentNotice -> Appointment -> Bool
stillApplies notice appointment =
  appointment.status /= AppointmentStatusCancelled || notice `elem` [AppointmentCancelled, CancelledByCustomer]
