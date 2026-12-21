module Web.Mail.Layout where

import Application.Helper.Format (formatPhone)
import Application.Theme (formatColor, themeVariables)
import Generated.Types
import IHP.HSX.Markup (Html)
import IHP.MailPrelude hiding (Html)

salonSender :: Text -> SalonSetting -> Address
salonSender senderAddress settings =
  Address {addressName = Just settings.salonName, addressEmail = senderAddress}

addressOf :: User -> Address
addressOf user =
  Address {addressName = Just user.name, addressEmail = fromMaybe "" user.email}

mailLayout :: SalonSetting -> Html -> Html
mailLayout settings content =
  [hsx|
    <div style="background: #f6f4f5; padding: 32px 16px; font-family: Helvetica, Arial, sans-serif; color: #2d1a21;">
      <div style="max-width: 520px; margin: 0 auto; background: #ffffff; border-radius: 12px; padding: 32px;">
        <p style="margin: 0 0 24px; font-size: 20px; font-weight: bold; color: #2d1a21;">{settings.salonName}</p>

        {content}

        <p style="margin: 32px 0 0; font-size: 13px; color: #6b545d;">{contactLine}</p>
      </div>
    </div>
  |]
  where
    contactLine = intercalate ", " (filter (/= "") [settings.salonName, settings.address, formattedPhone])
    formattedPhone = formatPhone settings.phone

mailButton :: SalonSetting -> Text -> Text -> Html
mailButton settings url label =
  [hsx|
    <p style="margin: 24px 0;">
      <a href={url} style={buttonStyle}>
        {label}
      </a>
    </p>
  |]
  where
    themeColor :: Text -> Text
    themeColor name = maybe "#000000" formatColor (lookup name (themeVariables settings))

    buttonStyle :: Text
    buttonStyle =
      "display: inline-block; padding: 12px 20px; border-radius: 8px; text-decoration: none; font-weight: bold; background: "
        <> themeColor "--color-primary"
        <> "; color: "
        <> themeColor "--color-primary-content"
        <> ";"
