module Application.Account where

import qualified Data.Text as Text
import qualified Data.UUID as UUID
import qualified Data.UUID.V4 as UUID
import Generated.Types
import IHP.ControllerPrelude
import Web.Types ()
import "crypton" Crypto.Hash (SHA256 (..), hashWith)

normalizeEmail :: Text -> Text
normalizeEmail = Text.toLower . Text.strip

passwordLinkValidity :: PasswordLinkPurpose -> NominalDiffTime
passwordLinkValidity = \case
  FirstAccess -> 7 * nominalDay
  ForgottenPassword -> 60 * 60

issuePasswordToken :: (?modelContext :: ModelContext) => PasswordLinkPurpose -> User -> IO Text
issuePasswordToken purpose user = do
  token <- newToken
  now <- getCurrentTime

  _ <-
    user
      |> set #passwordTokenHash (Just (hashToken token))
      |> set #passwordTokenExpiresAt (Just (addUTCTime (passwordLinkValidity purpose) now))
      |> updateRecord

  pure token

newToken :: IO Text
newToken = UUID.toText <$> UUID.nextRandom

hashToken :: Text -> Text
hashToken token = tshow (hashWith SHA256 (cs token :: ByteString))

fetchUserByPasswordToken :: (?modelContext :: ModelContext) => Text -> IO (Maybe User)
fetchUserByPasswordToken token = do
  now <- getCurrentTime

  query @User
    |> filterWhere (#passwordTokenHash, Just (hashToken token))
    |> filterWhereGreaterThan (#passwordTokenExpiresAt, Just now)
    |> fetchOneOrNothing

changePassword :: (?modelContext :: ModelContext) => Text -> User -> IO User
changePassword password user = do
  passwordHash <- hashPassword password

  user
    |> set #passwordHash (Just passwordHash)
    |> set #passwordTokenHash Nothing
    |> set #passwordTokenExpiresAt Nothing
    |> incrementField #sessionVersion
    |> set #failedLoginAttempts 0
    |> set #lockedAt Nothing
    |> updateRecord

isTeamMember :: User -> Bool
isTeamMember user = user.accessRole /= Customer

isTeamSignedIn :: (?request :: Request) => Bool
isTeamSignedIn = maybe False isTeamMember (currentUserOrNothing @User)

hasPassword :: User -> Bool
hasPassword user = isJust user.passwordHash
