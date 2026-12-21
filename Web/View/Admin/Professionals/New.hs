module Web.View.Admin.Professionals.New where

import Web.View.Component.Account
import Web.View.Component.ProfessionalForm
import Web.View.Prelude

data NewView = NewView
  { user :: User,
    services :: [Service],
    chosenServiceIds :: [Id Service]
  }

instance View NewView where
  beforeRender _ = setTitle "Novo profissional"

  html NewView {user, services, chosenServiceIds} =
    [hsx|
      {backLink (pathTo AdminProfessionalsAction) "Profissionais"}
      {pageHeader "Novo profissional" mempty}
      {renderForm user services chosenServiceIds}
    |]

renderForm :: User -> [Service] -> [Id Service] -> Html
renderForm user services chosenServiceIds =
  formFor'
    user
    (pathTo AdminCreateProfessionalAction)
    [hsx|
      <div class="panel grid gap-5">
        {contactFields True mempty}
        {renderServiceChoices services chosenServiceIds}
        <p class="muted text-sm">O profissional irá receber um e-mail com um link para criar a própria senha.</p>
        <div>{submitButton {label = "Cadastrar profissional"}}</div>
      </div>
    |]
