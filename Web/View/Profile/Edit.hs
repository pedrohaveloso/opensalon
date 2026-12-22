module Web.View.Profile.Edit where

import Web.View.Component.Account
import Web.View.Prelude

newtype EditView = EditView {user :: User}

instance View EditView where
  beforeRender _ = setTitle "Meus dados"

  html EditView {user} =
    [hsx|
      {pageHeader "Meus dados" endAllSessionsButton}
      <div class="panel">{renderForm user}</div>
    |]
    where
      endAllSessionsButton =
        confirmedAction (pathTo EndAllSessionsAction) "Sair de todos os dispositivos" "Você vai precisar entrar de novo em todos eles." "Sair de todos"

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
