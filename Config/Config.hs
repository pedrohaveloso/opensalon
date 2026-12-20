module Config where

import Generated.Types
import IHP.EnvVar
import IHP.FileStorage.Config
import IHP.FrameworkConfig
import IHP.LoginSupport.Middleware (authMiddleware)
import IHP.Mail.Types
import IHP.Prelude
import Network.Socket (PortNumber)
import Web.Types ()
import Web.View.CustomCSSFramework (customTailwind)

newtype MailSenderAddress = MailSenderAddress Text

config :: ConfigBuilder
config = do
  option customTailwind
  option (AuthMiddleware (authMiddleware @User))

  configureMail
  configureStorage

configureMail :: ConfigBuilder
configureMail = do
  host <- envOrDefault "SMTP_HOST" "127.0.0.1"
  port :: PortNumber <- envOrDefault "SMTP_PORT" 1025
  encryption <- envOrDefault "SMTP_ENCRYPTION" Unencrypted
  user <- envOrNothing "SMTP_USER"
  password <- envOrNothing "SMTP_PASSWORD"
  senderAddress <- envOrDefault "MAIL_FROM_ADDRESS" "nao-responda@localhost"

  option SMTP {host, port, credentials = (,) <$> user <*> password, encryption}
  option (MailSenderAddress senderAddress)

configureStorage :: ConfigBuilder
configureStorage = do
  bucket <- envOrNothing "S3_BUCKET"
  endpoint <- envOrNothing "S3_ENDPOINT"
  region <- envOrDefault "S3_REGION" "us-east-1"

  case (bucket, endpoint) of
    (Just bucket, Just endpoint) -> initMinioStorage endpoint bucket
    (Just bucket, Nothing) -> initS3Storage region bucket
    (Nothing, _) -> initStaticDirStorage
