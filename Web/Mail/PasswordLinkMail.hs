module Web.Mail.PasswordLinkMail where

import Config (MailSenderAddress (..))
import Generated.Types
import IHP.ControllerSupport (getAppConfig)
import IHP.MailPrelude hiding (Html)
import Web.Mail.Layout
import Web.Routes ()
import Web.Types

data PasswordLinkMail = PasswordLinkMail
  { purpose :: PasswordLinkPurpose,
    user :: User,
    token :: Text,
    settings :: SalonSetting
  }

instance BuildMail PasswordLinkMail where
  subject = case ?mail.purpose of
    FirstAccess -> "Crie sua senha para acessar " <> ?mail.settings.salonName
    ForgottenPassword -> "Crie uma nova senha"

  to mail = addressOf mail.user

  from = salonSender senderAddress ?mail.settings
    where
      MailSenderAddress senderAddress = getAppConfig @MailSenderAddress

  html PasswordLinkMail {purpose, user, token, settings} =
    mailLayout
      settings
      [hsx|
        <h1 style="margin: 0 0 12px; font-size: 22px;">Olá, {user.name}</h1>
        <p style="margin: 0; line-height: 1.5;">{explanation purpose}</p>

        {mailButton settings (urlTo (EditPasswordResetAction token)) "Criar senha"}
      |]

explanation :: PasswordLinkPurpose -> Text
explanation = \case
  FirstAccess -> "O salão criou uma conta para você. Use o link abaixo em até 7 dias para criar sua senha."
  ForgottenPassword -> "Recebemos um pedido para trocar sua senha. O link vale por 1 hora. Se não foi você, ignore esse e-mail."
