module Web.Controller.Admin.Appointments where

import Application.Booking.Conflicts
import Application.Booking.Details
import Application.Booking.Scheduling
import Application.Booking.Search
import qualified Data.Text as Text
import Web.Controller.Prelude
import Web.Form.BookingForm
import Web.Form.BookingMessage
import Web.Form.CustomerPicker
import Web.Form.ServiceStatus
import Web.Mail.Delivery
import Web.View.Admin.Appointments.Edit
import Web.View.Admin.Appointments.Index
import Web.View.Admin.Appointments.New
import Web.View.Admin.Appointments.Show

instance Controller AdminAppointmentsController where
  beforeAction = requireAdmin

  action AdminAppointmentsAction = autoRefresh do
    profiles <- fetchProfessionalProfiles
    conflictingAppointmentIds <- fetchConflictingAppointmentIds
    let filters = submittedFilters
    page <- fetchAppointmentPage filters conflictingAppointmentIds (paramOrDefault 1 "page")

    render IndexView {page, conflictingAppointmentIds, profiles, filters}
  action AdminShowAppointmentAction {appointmentId} = autoRefresh do
    details <- fetch appointmentId >>= fetchDetailsOf
    conflictingAppointmentIds <- fetchConflictingAppointmentIds

    render ShowView {details, hasConflict = appointmentId `elem` conflictingAppointmentIds}
  action AdminNewAppointmentAction = autoRefresh do
    form <- loadAdminForm Nothing
    render NewView {form, formError = Nothing}
  action AdminCreateAppointmentAction = do
    form <- loadAdminForm Nothing
    let refuse message = render NewView {form, formError = Just message}

    submitBooking refuse form \request ->
      bookAppointment Confirmed request >>= \case
        Left bookingError -> refuse (bookingErrorMessage bookingError)
        Right appointment -> do
          notifyCustomer AppointmentConfirmed appointment
          setSuccessMessage "Agendamento criado e confirmado."
          redirectTo (AdminShowAppointmentAction appointment.id)
  action AdminEditAppointmentAction {appointmentId} = autoRefresh do
    appointment <- fetch appointmentId
    form <- loadAdminForm (Just appointment)
    render EditView {form, formError = Nothing}
  action AdminUpdateAppointmentAction {appointmentId} = do
    appointment <- fetch appointmentId
    form <- loadAdminForm (Just appointment)
    let refuse message = render EditView {form, formError = Just message}

    submitBooking refuse form \request ->
      rescheduleAppointment KeepStatus appointment request >>= \case
        Left bookingError -> refuse (bookingErrorMessage bookingError)
        Right appointment -> do
          notifyCustomer AppointmentChanged appointment
          setSuccessMessage "Agendamento alterado."
          redirectTo (AdminShowAppointmentAction appointment.id)
  action AdminConfirmAppointmentAction {appointmentId} = do
    appointment <- fetch appointmentId

    confirmAppointment appointment >>= \case
      Left bookingError -> setErrorMessage (bookingErrorMessage bookingError)
      Right appointment -> do
        notifyCustomer AppointmentConfirmed appointment
        setSuccessMessage "Agendamento confirmado."

    redirectBackWithFallback (pathTo (AdminShowAppointmentAction appointmentId))
  action AdminCancelAppointmentAction {appointmentId} = do
    appointment <- fetch appointmentId

    cancelAppointment appointment >>= \case
      Left bookingError -> setErrorMessage (bookingErrorMessage bookingError)
      Right appointment -> do
        notifyCustomer AppointmentCancelled appointment
        setSuccessMessage "Agendamento cancelado."

    redirectTo (AdminShowAppointmentAction appointmentId)
  action AdminUpdateAppointmentServiceAction {appointmentServiceId} = do
    appointmentService <- fetch appointmentServiceId
    updateServiceStatus appointmentService (param "status")
    redirectTo (AdminShowAppointmentAction appointmentService.appointmentId)

loadAdminForm :: (?modelContext :: ModelContext, ?request :: Request) => Maybe Appointment -> IO BookingForm
loadAdminForm = \case
  Just appointment ->
    loadBookingForm (pathTo (AdminEditAppointmentAction appointment.id)) (Just appointment) Nothing (Just appointment.customerId)
  Nothing -> do
    picker <- loadCustomerPicker
    loadBookingForm (pathTo AdminNewAppointmentAction) Nothing (Just picker) ((.id) <$> picker.chosen)

submittedFilters :: (?request :: Request) => AppointmentFilters
submittedFilters =
  AppointmentFilters
    { period = submittedPeriod,
      status = find (\status -> inputValue status == paramOrDefault @Text "" "status") allEnumValues,
      professionalId = submittedId "professionalId",
      search = Text.strip (paramOrDefault "" "search"),
      onlyConflicts = paramOrDefault @Text "" "conflict" == "1"
    }
