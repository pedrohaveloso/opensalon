module Web.View.Registrations.New where

import Web.View.Component.Account
import Web.View.Prelude

newtype NewView = NewView {user :: User}

instance View NewView where
  beforeRender _ = setTitle "Criar conta"

  html NewView {user} =
    accountPage
      "Criar conta"
      [hsx|
        {renderForm user}
        <p class="mt-6">Já tem conta? <a href={NewSessionAction} class="text-link">Entrar</a></p>
      |]

renderForm :: User -> Html
renderForm user =
  formFor'
    user
    (pathTo CreateRegistrationAction)
    [hsx|
      <div class="grid gap-4">
        {contactFields True (passwordInput "Senha" True (passwordErrorOf user))}
        <div>{submitButton {label = "Criar conta"}}</div>
      </div>
    |]
