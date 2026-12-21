module Web.Form.ServiceStatus where

import Application.Booking.Scheduling
import Web.Controller.Prelude
import Web.Form.BookingMessage

updateServiceStatus :: (?modelContext :: ModelContext, ?request :: Request) => AppointmentService -> AppointmentServiceStatus -> IO ()
updateServiceStatus appointmentService status =
  changeServiceStatus appointmentService status >>= \case
    Left bookingError -> setErrorMessage (bookingErrorMessage bookingError)
    Right _ -> setSuccessMessage "Status do serviço atualizado."
