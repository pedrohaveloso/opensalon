module Web.Form.ServiceStatus where

import Application.Booking.Scheduling
import Web.Controller.Prelude
import Web.Form.BookingMessage
import Web.Mail.Delivery

updateServiceStatus :: (?modelContext :: ModelContext, ?request :: Request) => AppointmentService -> AppointmentServiceStatus -> IO ()
updateServiceStatus appointmentService status =
  changeServiceStatus appointmentService status >>= \case
    Left bookingError -> setErrorMessage (bookingErrorMessage bookingError)
    Right change -> do
      appointment <- fetch appointmentService.appointmentId
      forEach (noticeOfChange change) (`notifyCustomer` appointment)
      setSuccessMessage "Status do serviço atualizado."

noticeOfChange :: ServiceChange -> Maybe AppointmentNotice
noticeOfChange = \case
  ServiceUpdated -> Nothing
  ServiceCancelled -> Just AppointmentChanged
  LastServiceCancelled -> Just AppointmentCancelled
