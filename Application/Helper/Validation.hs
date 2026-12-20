module Application.Helper.Validation where

import Application.Account (normalizeEmail)
import Application.Helper.Format (onlyDigits)
import Application.Helper.Limits
import qualified Data.Text as Text
import Generated.Types
import IHP.ControllerPrelude

isFilled :: Text -> ValidatorResult
isFilled value
  | Text.null (Text.strip value) = Failure "Preencha esse campo."
  | otherwise = Success

isValidEmail :: Text -> ValidatorResult
isValidEmail = isEmail |> withCustomErrorMessage "Informe um e-mail válido, como nome@exemplo.com."

isValidPhone :: Text -> ValidatorResult
isValidPhone phone
  | Text.length phone `elem` [10, 11] = Success
  | otherwise = Failure "Informe o telefone com DDD, como (14) 99111-1111."

isStrongPassword :: Text -> ValidatorResult
isStrongPassword password
  | Text.length password < minimumPasswordLength = Failure ("A senha precisa ter pelo menos " <> tshow minimumPasswordLength <> " caracteres.")
  | otherwise = hasAtMost maximumPasswordLength password

hasAtMost :: Int -> Text -> ValidatorResult
hasAtMost maximumLength value
  | Text.length value <= maximumLength = Success
  | otherwise = Failure ("Use no máximo " <> tshow maximumLength <> " caracteres.")

isPositive :: Int -> ValidatorResult
isPositive number
  | number > 0 = Success
  | otherwise = Failure "Informe um número maior que zero."

isNotNegative :: Int -> ValidatorResult
isNotNegative number
  | number >= 0 = Success
  | otherwise = Failure "Informe zero ou um número maior."

isAtMost :: Int -> Int -> ValidatorResult
isAtMost maximum number
  | number <= maximum = Success
  | otherwise = Failure ("Informe um número até " <> tshow maximum <> ".")

fillContact :: (?request :: Request) => User -> User
fillContact user =
  user
    |> set #name (Text.strip (paramOrDefault "" "name"))
    |> set #email (submittedEmail (paramOrDefault "" "email"))
    |> set #phone (onlyDigits (paramOrDefault "" "phone"))
    |> validateField #name isFilled
    |> validateField #name (hasAtMost maximumNameLength)
    |> validateField #phone isValidPhone
    |> validateField #email (validateMaybe isValidEmail)
    |> validateField #email (validateMaybe (hasAtMost maximumEmailLength))

submittedEmail :: Text -> Maybe Text
submittedEmail email
  | Text.null (normalizeEmail email) = Nothing
  | otherwise = Just (normalizeEmail email)

requireEmail :: User -> User
requireEmail user
  | isNothing user.email = attachFailure #email "Preencha esse campo." user
  | otherwise = user

validateEmailIsUnused :: (?modelContext :: ModelContext) => User -> IO User
validateEmailIsUnused user = do
  owner <- case user.email of
    Just email -> query @User |> filterWhere (#email, Just email) |> fetchOneOrNothing
    Nothing -> pure Nothing

  pure case owner of
    Just owner | owner.id /= user.id -> attachFailure #email "Esse e-mail já está cadastrado." user
    _ -> user
