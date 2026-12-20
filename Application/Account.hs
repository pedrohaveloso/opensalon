module Application.Account where

import qualified Data.Text as Text
import Generated.Types
import IHP.ControllerPrelude

normalizeEmail :: Text -> Text
normalizeEmail = Text.toLower . Text.strip

changePassword :: (?modelContext :: ModelContext) => Text -> User -> IO User
changePassword password user = do
  passwordHash <- hashPassword password

  user
    |> set #passwordHash (Just passwordHash)
    |> set #failedLoginAttempts 0
    |> set #lockedAt Nothing
    |> updateRecord

hasPassword :: User -> Bool
hasPassword user = isJust user.passwordHash
