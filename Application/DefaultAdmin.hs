module Application.DefaultAdmin where

import Application.Account
import Application.EmailConfirmation
import Generated.Types
import IHP.ControllerPrelude

data AdminCredentials = AdminCredentials
  { name :: Text,
    email :: Text,
    phone :: Text,
    password :: Text
  }

data AdminCreation
  = AdminCreated User
  | AdminAlreadyExists User
  | EmailBelongsToAnotherUser User

createDefaultAdmin :: (?modelContext :: ModelContext) => AdminCredentials -> IO AdminCreation
createDefaultAdmin credentials = do
  let email = normalizeEmail credentials.email
  owner <- query @User |> filterWhere (#email, Just email) |> fetchOneOrNothing

  case owner of
    Just user | user.accessRole == Admin -> pure (AdminAlreadyExists user)
    Just user -> pure (EmailBelongsToAnotherUser user)
    Nothing -> do
      admin <-
        newRecord @User
          |> set #name credentials.name
          |> set #email (Just email)
          |> set #phone credentials.phone
          |> set #accessRole Admin
          |> createRecord

      AdminCreated <$> (changePassword credentials.password admin >>= confirmEmail)
