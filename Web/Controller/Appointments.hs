module Web.Controller.Appointments where

import Application.Booking.Details
import Application.Booking.Period
import Application.Booking.Rules
import Application.Booking.Scheduling
import Application.Clock
import Application.EmailConfirmation
import Application.Salon (fetchSalonSettings)
import Web.Controller.Prelude
import Web.Form.BookingForm
import Web.Form.BookingMessage
import Web.Mail.Delivery
import Web.View.Appointments.Edit
import Web.View.Appointments.Index
import Web.View.Appointments.New
import Web.View.Appointments.Show

instance Controller AppointmentsController where
  beforeAction = requireCustomer

  action AppointmentsAction = liveUpdates do
    today <- currentSalonDay
    let period = submittedPeriod

    appointments <-
      query @Appointment
        |> filterWhere (#customerId, currentUserId)
        |> startingWithin period
        |> orderByDesc #startsAt
        |> fetch
        >>= fetchDetails

    render IndexView {appointments, period, today}
  action ShowAppointmentAction {appointmentId} = liveUpdates do
    appointment <- fetchOwnAppointment appointmentId
    details <- fetchDetailsOf appointment
    settings <- fetchSalonSettings
    today <- currentSalonDay

    render ShowView {details, settings, today}
  action NewAppointmentAction = do
    requireConfirmedEmail

    liveUpdates do
      form <- loadCustomerForm Nothing
      render NewView {form, formError = Nothing}
  action CreateAppointmentAction = do
    requireConfirmedEmail
    form <- loadCustomerForm Nothing
    let refuse message = render NewView {form, formError = Just message}

    submitBooking refuse form \request ->
      bookAppointment AppointmentStatusPending request >>= \case
        Left bookingError -> refuse (bookingErrorMessage bookingError)
        Right appointment -> do
          notifyCustomer RequestReceived appointment
          setSuccessMessage "Pedido enviado."
          redirectTo (ShowAppointmentAction appointment.id)
  action EditAppointmentAction {appointmentId} = liveUpdates do
    appointment <- fetchOwnAppointment appointmentId
    requireCustomerChange appointment

    form <- loadCustomerForm (Just appointment)
    render EditView {form, formError = Nothing}
  action UpdateAppointmentAction {appointmentId} = do
    appointment <- fetchOwnAppointment appointmentId
    requireCustomerChange appointment

    form <- loadCustomerForm (Just appointment)
    let refuse message = render EditView {form, formError = Just message}

    submitBooking refuse form \request ->
      rescheduleAppointment RequireConfirmation appointment request >>= \case
        Left bookingError -> refuse (bookingErrorMessage bookingError)
        Right appointment -> do
          notifyCustomer RequestReceived appointment
          setSuccessMessage "Agendamento alterado."
          redirectTo (ShowAppointmentAction appointment.id)
  action CancelAppointmentAction {appointmentId} = do
    appointment <- fetchOwnAppointment appointmentId
    requireCustomerChange appointment

    cancelAppointment appointment >>= \case
      Left bookingError -> setErrorMessage (bookingErrorMessage bookingError)
      Right appointment -> do
        notifyCustomer CancelledByCustomer appointment
        setSuccessMessage "Agendamento cancelado."

    redirectTo (ShowAppointmentAction appointment.id)

requireConfirmedEmail :: (?request :: Request, ?respond :: Respond) => IO ()
requireConfirmedEmail =
  unless (hasConfirmedEmail currentUser) do
    setErrorMessage "Confirme seu e-mail antes de agendar."
    earlyReturn (redirectTo AppointmentsAction)

loadCustomerForm :: (?modelContext :: ModelContext, ?request :: Request, ?respond :: Respond) => Maybe Appointment -> IO BookingForm
loadCustomerForm editedAppointment = loadBookingForm submitPath editedAppointment Nothing (Just currentUserId)
  where
    submitPath = maybe (pathTo NewAppointmentAction) (pathTo . EditAppointmentAction . (.id)) editedAppointment

fetchOwnAppointment :: (?modelContext :: ModelContext, ?request :: Request, ?respond :: Respond) => Id Appointment -> IO Appointment
fetchOwnAppointment appointmentId = do
  appointment <- fetch appointmentId
  accessDeniedUnless (appointment.customerId == currentUserId)
  pure appointment

requireCustomerChange :: (?modelContext :: ModelContext, ?request :: Request, ?respond :: Respond) => Appointment -> IO ()
requireCustomerChange appointment = do
  settings <- fetchSalonSettings
  today <- currentSalonDay
  appointmentServices <- fetchAppointmentServices appointment

  let isOnTime = isWithinChangeDeadline settings.changeDeadlineInDays today appointment.startsAt.localDay
  let isChangeable = canBeRescheduled appointment.status (map (.status) appointmentServices)

  unless (isOnTime && isChangeable) do
    setErrorMessage (if isChangeable then "O prazo para alterar pelo site terminou." else bookingErrorMessage AppointmentAlreadyStarted)
    earlyReturn (redirectTo (ShowAppointmentAction appointment.id))
