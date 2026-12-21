module Web.View.Admin.Customers.Index where

import Application.Account (hasPassword)
import Application.Pagination
import Web.View.Prelude

data IndexView = IndexView
  { page :: ResultPage User,
    search :: Text
  }

instance View IndexView where
  beforeRender _ = setTitle "Clientes"

  html IndexView {page, search} =
    [hsx|
      {pageHeader "Clientes" newCustomerLink}

      <form method="GET" action={AdminCustomersAction} class="mb-6 flex flex-wrap items-end gap-3">
        <label>
          <span class="field-label">Buscar</span>
          <input type="search" name="search" value={search} placeholder="Nome ou telefone" class="input w-72"/>
        </label>
        <button type="submit" class="btn btn-surface">Buscar</button>
      </form>

      {if null page.items then noCustomers else customerTable}
    |]
    where
      newCustomerLink = [hsx|<a href={AdminNewCustomerAction} class="btn btn-primary">Novo cliente</a>|]
      noCustomers = emptyState "Nenhum cliente encontrado" mempty

      customerTable =
        [hsx|
          <div class="overflow-x-auto rounded-box border border-base-300 bg-base-100">
            <table class="table">
              <thead>
                <tr>
                  <th>Nome</th>
                  <th>Telefone</th>
                  <th>E-mail</th>
                  <th>Acesso ao site</th>
                </tr>
              </thead>
              <tbody>{forEach page.items renderRow}</tbody>
            </table>
          </div>
          {pageNavigation page}
        |]

      renderRow customer =
        [hsx|
          <tr class="relative hover:bg-base-200">
            <td><a href={AdminShowCustomerAction customer.id} class="text-link row-link">{customer.name}</a></td>
            <td class="whitespace-nowrap tabular-nums">{formatPhone customer.phone}</td>
            <td>{fromMaybe "Sem e-mail" customer.email}</td>
            <td>{accessLabel customer}</td>
          </tr>
        |]

accessLabel :: User -> Text
accessLabel customer
  | hasPassword customer = "Já criou a senha"
  | isJust customer.email = "Ainda não criou a senha"
  | otherwise = "Só por telefone"
