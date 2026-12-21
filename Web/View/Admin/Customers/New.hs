module Web.View.Admin.Customers.New where

import Web.View.Component.Account
import Web.View.Prelude

newtype NewView = NewView {customer :: User}

instance View NewView where
  beforeRender _ = setTitle "Novo cliente"

  html NewView {customer} =
    [hsx|
      {backLink (pathTo AdminCustomersAction) "Clientes"}
      {pageHeader "Novo cliente" mempty}
      {renderForm customer}
    |]

renderForm :: User -> Html
renderForm customer =
  formFor'
    customer
    (pathTo AdminCreateCustomerAction)
    [hsx|
      <div class="panel grid gap-4">
        {contactFields False mempty}
        <p class="muted text-sm">Caso informe o e-mail, o cliente irá receber um link para criar a própria senha e conseguir acessar o site.</p>
        <div>{submitButton {label = "Cadastrar cliente"}}</div>
      </div>
    |]
