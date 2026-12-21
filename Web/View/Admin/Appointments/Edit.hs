module Web.View.Admin.Appointments.Edit where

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
      {forEach form.editedDetails renderHeader}
      {renderBookingForm "Salvar alteração" formError form}
    |]
    where
      renderHeader details =
        [hsx|
          {backLink (pathTo (AdminShowAppointmentAction details.appointment.id)) "Voltar ao agendamento"}
          {pageHeader ("Alterar agendamento de " <> details.customer.name) mempty}
        |]
