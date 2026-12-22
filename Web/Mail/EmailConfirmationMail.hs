module Web.Mail.EmailConfirmationMail where

import Config (MailSenderAddress (..))
import Generated.Types
import IHP.ControllerSupport (getAppConfig)
import IHP.MailPrelude hiding (Html)
import Web.Mail.Layout
import Web.Routes ()
import Web.Types

data EmailConfirmationMail = EmailConfirmationMail
  { user :: User,
    token :: Text,
    settings :: SalonSetting
  }

instance BuildMail EmailConfirmationMail where
  subject = "Confirme seu e-mail"

  to mail = addressOf mail.user

  from = salonSender senderAddress ?mail.settings
    where
      MailSenderAddress senderAddress = getAppConfig @MailSenderAddress

  html EmailConfirmationMail {user, token, settings} =
    mailLayout
      settings
      [hsx|
        <h1 style="margin: 0 0 12px; font-size: 22px;">Olá, {user.name}</h1>
        <p style="margin: 0; line-height: 1.5;">
          Confirme seu e-mail para marcar horários pelo site. O link vale por 7 dias. Se você não tem conta no salão, ignore esse e-mail.
        </p>

        {mailButton settings (urlTo (ConfirmEmailAction token)) "Confirmar e-mail"}
      |]
