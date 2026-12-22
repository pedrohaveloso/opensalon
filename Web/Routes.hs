module Web.Routes where

import IHP.RouterPrelude
import Web.Types

[routes|webRoutes
GET  /                                                       HomeAction

GET  /service                                                ServicesAction
GET  /service/{serviceId}                                    ShowServiceAction

GET  /login                                                  NewSessionAction
POST /login                                                  CreateSessionAction
POST /logout                                                 DeleteSessionAction
POST /logout/all                                             EndAllSessionsAction

GET  /register                                               NewRegistrationAction
POST /register                                               CreateRegistrationAction

POST /confirm-email                                          ResendEmailConfirmationAction
GET  /confirm-email/{token}                                  ConfirmEmailAction

GET  /reset-password                                         NewPasswordResetAction
POST /reset-password                                         CreatePasswordResetAction
GET  /reset-password/reset/{token}                           EditPasswordResetAction
POST /reset-password/reset/{token}                           UpdatePasswordResetAction

GET  /profile/edit                                           EditProfileAction
POST /profile/edit                                           UpdateProfileAction

GET  /appointment                                            AppointmentsAction
GET  /appointment/new                                        NewAppointmentAction
POST /appointment/new                                        CreateAppointmentAction
GET  /appointment/{appointmentId}                            ShowAppointmentAction
GET  /appointment/{appointmentId}/edit                       EditAppointmentAction
POST /appointment/{appointmentId}/edit                       UpdateAppointmentAction
POST /appointment/{appointmentId}/cancel                     CancelAppointmentAction

GET  /schedule                                               ScheduleAction
POST /schedule/service/{appointmentServiceId}/status         UpdateScheduledServiceAction

GET  /admin                                                  AdminDashboardAction

GET  /admin/appointment                                      AdminAppointmentsAction
GET  /admin/appointment/new                                  AdminNewAppointmentAction
POST /admin/appointment/new                                  AdminCreateAppointmentAction
GET  /admin/appointment/{appointmentId}                      AdminShowAppointmentAction
GET  /admin/appointment/{appointmentId}/edit                 AdminEditAppointmentAction
POST /admin/appointment/{appointmentId}/edit                 AdminUpdateAppointmentAction
POST /admin/appointment/{appointmentId}/confirm              AdminConfirmAppointmentAction
POST /admin/appointment/{appointmentId}/cancel               AdminCancelAppointmentAction
POST /admin/appointment/service/{appointmentServiceId}/status AdminUpdateAppointmentServiceAction

GET  /admin/customer                                         AdminCustomersAction
GET  /admin/customer/new                                     AdminNewCustomerAction
POST /admin/customer/new                                     AdminCreateCustomerAction
GET  /admin/customer/{userId}                                AdminShowCustomerAction
GET  /admin/customer/{userId}/edit                           AdminEditCustomerAction
POST /admin/customer/{userId}/edit                           AdminUpdateCustomerAction
POST /admin/user/{userId}/access-link                        AdminSendAccessLinkAction

GET  /admin/service                                          AdminServicesAction
GET  /admin/service/new                                      AdminNewServiceAction
POST /admin/service/new                                      AdminCreateServiceAction
GET  /admin/service/{serviceId}/edit                         AdminEditServiceAction
POST /admin/service/{serviceId}/edit                         AdminUpdateServiceAction
POST /admin/service/{serviceId}/image                        AdminCreateServiceImagesAction
POST /admin/service/image/{serviceImageId}/delete            AdminDeleteServiceImageAction

GET  /admin/professional                                     AdminProfessionalsAction
GET  /admin/professional/new                                 AdminNewProfessionalAction
POST /admin/professional/new                                 AdminCreateProfessionalAction
POST /admin/professional/self                                AdminCreateOwnProfessionalAction
GET  /admin/professional/{professionalId}/edit               AdminEditProfessionalAction
POST /admin/professional/{professionalId}/edit               AdminUpdateProfessionalAction
GET  /admin/professional/{professionalId}/schedule           AdminEditProfessionalScheduleAction
POST /admin/professional/{professionalId}/schedule           AdminUpdateProfessionalScheduleAction

GET  /admin/business-hour                                    AdminEditBusinessHoursAction
POST /admin/business-hour                                    AdminUpdateBusinessHoursAction

GET  /admin/closure                                          AdminClosuresAction
GET  /admin/closure/new                                      AdminNewClosureAction
POST /admin/closure/new                                      AdminCreateClosureAction
POST /admin/closure/{closureId}/delete                       AdminDeleteClosureAction

GET  /admin/report/weekly                                    AdminWeeklyReportAction

GET  /admin/setting                                          AdminEditSettingsAction
POST /admin/setting                                          AdminUpdateSettingsAction
POST /admin/setting/theme                                    AdminUpdateThemeAction
POST /admin/setting/slide                                    AdminCreateCarouselSlidesAction
POST /admin/setting/slide/{carouselSlideId}/delete           AdminDeleteCarouselSlideAction
|]
