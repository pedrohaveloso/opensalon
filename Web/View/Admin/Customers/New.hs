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
        <div>{submitButton {label = "Cadastrar cliente"}}</div>
      </div>
    |]
