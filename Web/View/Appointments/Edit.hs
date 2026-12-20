module Web.View.Appointments.Edit where

import Application.Booking.Details
import Web.Form.BookingForm
import Web.View.Component.BookingForm
import Web.View.Prelude

data EditView = EditView
  { form :: BookingForm,
    formError :: Maybe Text
  }

instance View EditView where
  beforeRender _ = setTitle "Alterar agendamento"

  html EditView {form, formError} =
    [hsx|
      {forEach form.editedDetails linkToAppointment}
      {pageHeader "Alterar agendamento" mempty}
      {renderBookingForm "Salvar alteração" formError form}
    |]
    where
      linkToAppointment details = backLink (pathTo (ShowAppointmentAction details.appointment.id)) "Voltar ao agendamento"
