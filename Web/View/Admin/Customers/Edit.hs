module Web.View.Admin.Customers.Edit where

import Application.Account (hasPassword)
import Web.View.Component.Account
import Web.View.Prelude

newtype EditView = EditView {customer :: User}

instance View EditView where
  beforeRender _ = setTitle "Editar cliente"

  html EditView {customer} =
    [hsx|
      {backLink (pathTo (AdminShowCustomerAction customer.id)) "Voltar ao cliente"}
      {pageHeader "Editar cliente" mempty}
      {renderForm customer}
    |]

renderForm :: User -> Html
renderForm customer =
  formFor'
    customer
    (pathTo (AdminUpdateCustomerAction customer.id))
    [hsx|
      <div class="panel grid gap-4">
        {contactFields (hasPassword customer) mempty}
        <div>{submitButton {label = "Salvar cliente"}}</div>
      </div>
    |]
