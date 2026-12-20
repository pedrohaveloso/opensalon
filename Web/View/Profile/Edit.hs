module Web.View.Profile.Edit where

import Web.View.Component.Account
import Web.View.Prelude

newtype EditView = EditView {user :: User}

instance View EditView where
  beforeRender _ = setTitle "Meus dados"

  html EditView {user} = accountPage "Meus dados" (renderForm user)

renderForm :: User -> Html
renderForm user =
  formFor'
    user
    (pathTo UpdateProfileAction)
    [hsx|
      <div class="grid gap-4">
        {contactFields True (passwordInput "Nova senha (deixe em branco para manter)" False (passwordErrorOf user))}
        <div>{submitButton {label = "Salvar dados"}}</div>
      </div>
    |]
