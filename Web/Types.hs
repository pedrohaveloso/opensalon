module Web.Types where

import Generated.Types
import IHP.LoginSupport.Types
import IHP.ModelSupport
import IHP.Prelude

data WebApplication = WebApplication deriving (Eq, Show)

type instance CurrentUserRecord = User

instance HasNewSessionUrl User where
  newSessionUrl _ = "/login"

data HomeController
  = HomeAction
  deriving (Eq, Show, Data)

data ServicesController
  = ServicesAction
  | ShowServiceAction {serviceId :: !(Id Service)}
  deriving (Eq, Show, Data)

data SessionsController
  = NewSessionAction
  | CreateSessionAction
  | DeleteSessionAction
  | EndAllSessionsAction
  deriving (Eq, Show, Data)

data RegistrationsController
  = NewRegistrationAction
  | CreateRegistrationAction
  deriving (Eq, Show, Data)

data EmailConfirmationsController
  = ResendEmailConfirmationAction
  | ConfirmEmailAction {token :: !Text}
  deriving (Eq, Show, Data)

data PasswordResetsController
  = NewPasswordResetAction
  | CreatePasswordResetAction
  | EditPasswordResetAction {token :: !Text}
  | UpdatePasswordResetAction {token :: !Text}
  deriving (Eq, Show, Data)

data ProfileController
  = EditProfileAction
  | UpdateProfileAction
  deriving (Eq, Show, Data)

data AppointmentsController
  = AppointmentsAction
  | NewAppointmentAction
  | CreateAppointmentAction
  | ShowAppointmentAction {appointmentId :: !(Id Appointment)}
  | EditAppointmentAction {appointmentId :: !(Id Appointment)}
  | UpdateAppointmentAction {appointmentId :: !(Id Appointment)}
  | CancelAppointmentAction {appointmentId :: !(Id Appointment)}
  deriving (Eq, Show, Data)

data ScheduleController
  = ScheduleAction
  | UpdateScheduledServiceAction {appointmentServiceId :: !(Id AppointmentService)}
  deriving (Eq, Show, Data)

data AdminDashboardController
  = AdminDashboardAction
  deriving (Eq, Show, Data)

data AdminAppointmentsController
  = AdminAppointmentsAction
  | AdminNewAppointmentAction
  | AdminCreateAppointmentAction
  | AdminShowAppointmentAction {appointmentId :: !(Id Appointment)}
  | AdminEditAppointmentAction {appointmentId :: !(Id Appointment)}
  | AdminUpdateAppointmentAction {appointmentId :: !(Id Appointment)}
  | AdminConfirmAppointmentAction {appointmentId :: !(Id Appointment)}
  | AdminCancelAppointmentAction {appointmentId :: !(Id Appointment)}
  | AdminUpdateAppointmentServiceAction {appointmentServiceId :: !(Id AppointmentService)}
  deriving (Eq, Show, Data)

data AdminCustomersController
  = AdminCustomersAction
  | AdminNewCustomerAction
  | AdminCreateCustomerAction
  | AdminShowCustomerAction {userId :: !(Id User)}
  | AdminEditCustomerAction {userId :: !(Id User)}
  | AdminUpdateCustomerAction {userId :: !(Id User)}
  | AdminSendAccessLinkAction {userId :: !(Id User)}
  deriving (Eq, Show, Data)

data AdminServicesController
  = AdminServicesAction
  | AdminNewServiceAction
  | AdminCreateServiceAction
  | AdminEditServiceAction {serviceId :: !(Id Service)}
  | AdminUpdateServiceAction {serviceId :: !(Id Service)}
  | AdminCreateServiceImagesAction {serviceId :: !(Id Service)}
  | AdminDeleteServiceImageAction {serviceImageId :: !(Id ServiceImage)}
  deriving (Eq, Show, Data)

data AdminProfessionalsController
  = AdminProfessionalsAction
  | AdminNewProfessionalAction
  | AdminCreateProfessionalAction
  | AdminCreateOwnProfessionalAction
  | AdminEditProfessionalAction {professionalId :: !(Id Professional)}
  | AdminUpdateProfessionalAction {professionalId :: !(Id Professional)}
  | AdminEditProfessionalScheduleAction {professionalId :: !(Id Professional)}
  | AdminUpdateProfessionalScheduleAction {professionalId :: !(Id Professional)}
  deriving (Eq, Show, Data)

data AdminBusinessHoursController
  = AdminEditBusinessHoursAction
  | AdminUpdateBusinessHoursAction
  deriving (Eq, Show, Data)

data AdminClosuresController
  = AdminClosuresAction
  | AdminNewClosureAction
  | AdminCreateClosureAction
  | AdminDeleteClosureAction {closureId :: !(Id Closure)}
  deriving (Eq, Show, Data)

data AdminReportsController
  = AdminWeeklyReportAction
  deriving (Eq, Show, Data)

data AdminSettingsController
  = AdminEditSettingsAction
  | AdminUpdateSettingsAction
  | AdminUpdateThemeAction
  | AdminCreateCarouselSlidesAction
  | AdminDeleteCarouselSlideAction {carouselSlideId :: !(Id CarouselSlide)}
  deriving (Eq, Show, Data)
