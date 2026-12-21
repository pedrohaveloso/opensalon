module Web.View.PasswordResets.Edit where

import Web.View.Component.Account
import Web.View.Prelude

data EditView = EditView
  { token :: Text,
    passwordError :: Maybe Text
  }

instance View EditView where
  beforeRender _ = setTitle "Criar senha"

  html EditView {token, passwordError} =
    accountPage
      "Criar senha"
      [hsx|
        <form method="POST" action={UpdatePasswordResetAction token} class="grid gap-4">
          {passwordInput "Nova senha" True passwordError}
          <div><button type="submit" class="btn btn-primary">Salvar senha</button></div>
        </form>
      |]
