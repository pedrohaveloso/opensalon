module Application.EmailConfirmation where

import Application.Account
import Generated.Types
import IHP.ControllerPrelude

confirmationLinkValidity :: NominalDiffTime
confirmationLinkValidity = 7 * nominalDay

timeBetweenConfirmationMails :: NominalDiffTime
timeBetweenConfirmationMails = 60

hasConfirmedEmail :: User -> Bool
hasConfirmedEmail user = isJust user.emailConfirmedAt

issueConfirmationToken :: (?modelContext :: ModelContext) => User -> IO Text
issueConfirmationToken user = do
  token <- newToken
  now <- getCurrentTime

  _ <-
    user
      |> set #emailTokenHash (Just (hashToken token))
      |> set #emailTokenExpiresAt (Just (addUTCTime confirmationLinkValidity now))
      |> updateRecord

  pure token

fetchUserByConfirmationToken :: (?modelContext :: ModelContext) => Text -> IO (Maybe User)
fetchUserByConfirmationToken token = do
  now <- getCurrentTime

  query @User
    |> filterWhere (#emailTokenHash, Just (hashToken token))
    |> filterWhereGreaterThan (#emailTokenExpiresAt, Just now)
    |> fetchOneOrNothing

confirmEmail :: (?modelContext :: ModelContext) => User -> IO User
confirmEmail user = do
  now <- getCurrentTime
  user |> set #emailConfirmedAt (Just now) |> updateRecord

discardLinksOfOldEmail :: User -> User -> User
discardLinksOfOldEmail original user
  | user.email == original.email = user
  | otherwise =
      user
        |> set #emailConfirmedAt Nothing
        |> set #emailTokenHash Nothing
        |> set #emailTokenExpiresAt Nothing
        |> set #passwordTokenHash Nothing
        |> set #passwordTokenExpiresAt Nothing

hasRecentConfirmationMail :: (?modelContext :: ModelContext) => User -> IO Bool
hasRecentConfirmationMail user = do
  now <- getCurrentTime

  query @EmailConfirmationJob
    |> filterWhere (#userId, user.id)
    |> filterWhereGreaterThan (#createdAt, addUTCTime (-timeBetweenConfirmationMails) now)
    |> fetchExists
