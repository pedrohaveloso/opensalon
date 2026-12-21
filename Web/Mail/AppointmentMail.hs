module Web.Mail.AppointmentMail where

import Application.Booking.Details
import Application.Helper.Format
import Config (MailSenderAddress (..))
import Generated.Types
import IHP.ControllerSupport (getAppConfig)
import IHP.HSX.Markup (Html)
import IHP.MailPrelude hiding (Html)
import Web.Mail.Layout
import Web.Routes ()
import Web.Types

data AppointmentMail = AppointmentMail
  { notice :: AppointmentNotice,
    details :: AppointmentDetails,
    settings :: SalonSetting
  }

instance BuildMail AppointmentMail where
  subject = noticeTitle ?mail.notice <> ": " <> formatDateTime ?mail.details.appointment.startsAt

  to mail = addressOf mail.details.customer

  from = salonSender senderAddress ?mail.settings
    where
      MailSenderAddress senderAddress = getAppConfig @MailSenderAddress

  html AppointmentMail {notice, details, settings} =
    mailLayout
      settings
      [hsx|
        <h1 style="margin: 0 0 12px; font-size: 22px;">{noticeTitle notice}</h1>
        <p style="margin: 0 0 20px; line-height: 1.5;">Olá, {details.customer.name}. {noticeMessage notice}</p>

        <p style="margin: 0 0 12px; font-weight: bold;">{capitalize (formatDateTime details.appointment.startsAt)}</p>

        <table style="width: 100%; border-collapse: collapse;">
          {forEach (relevantServices details) renderBookedService}
        </table>

        <p style="margin: 16px 0 0; font-weight: bold;">Total: {formatPrice (totalInCents details)}</p>

        {mailButton settings (urlTo (ShowAppointmentAction details.appointment.id)) "Ver agendamento"}
      |]

renderBookedService :: BookedService -> Html
renderBookedService bookedService =
  [hsx|
    <tr>
      <td style="padding: 8px 0; border-top: 1px solid #eadfe2;">
        {formatHour bookedService.record.startsAt} {bookedService.service.name}, com {bookedService.professionalName}
      </td>
      <td style="padding: 8px 0; border-top: 1px solid #eadfe2; text-align: right;">
        {formatPrice bookedService.record.priceInCents}
      </td>
    </tr>
  |]

noticeTitle :: AppointmentNotice -> Text
noticeTitle = \case
  RequestReceived -> "Recebemos seu pedido"
  AppointmentConfirmed -> "Agendamento confirmado"
  AppointmentChanged -> "Agendamento alterado"
  AppointmentCancelled -> "Agendamento cancelado"
  CancelledByCustomer -> "Agendamento cancelado"

noticeMessage :: AppointmentNotice -> Text
noticeMessage = \case
  RequestReceived -> "O salão vai confirmar seu horário em breve."
  AppointmentConfirmed -> "Esperamos você no horário abaixo."
  AppointmentChanged -> "O salão alterou seu agendamento."
  AppointmentCancelled -> "O salão cancelou o agendamento abaixo."
  CancelledByCustomer -> "Você cancelou o agendamento abaixo."
