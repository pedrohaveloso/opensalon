module Web.View.Appointments.New where

import Web.Form.BookingForm
import Web.View.Component.BookingForm
import Web.View.Prelude

data NewView = NewView
  { form :: BookingForm,
    formError :: Maybe Text
  }

instance View NewView where
  beforeRender _ = setTitle "Agendar"

  html NewView {form, formError} =
    [hsx|
      {pageHeader "Agendar" mempty}
      {renderBookingForm "Agendar" formError form}
    |]
