module Web.View.Admin.Appointments.New where

import Web.Form.BookingForm
import Web.View.Component.BookingForm
import Web.View.Prelude

data NewView = NewView
  { form :: BookingForm,
    formError :: Maybe Text
  }

instance View NewView where
  beforeRender _ = setTitle "Novo agendamento"

  html NewView {form, formError} =
    [hsx|
      {backLink (pathTo AdminAppointmentsAction) "Agendamentos"}
      {pageHeader "Novo agendamento" mempty}
      {renderBookingForm "Criar agendamento" formError form}
    |]
