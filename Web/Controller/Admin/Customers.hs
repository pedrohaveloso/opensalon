module Web.Controller.Admin.Customers where

import Application.Account
import Application.Booking.Details
import Application.CustomerSearch
import Application.EmailConfirmation
import qualified Data.Text as Text
import Web.Controller.Prelude
import Web.Mail.Delivery
import Web.View.Admin.Customers.Edit
import Web.View.Admin.Customers.Index
import Web.View.Admin.Customers.New
import Web.View.Admin.Customers.Show

instance Controller AdminCustomersController where
  beforeAction = requireAdmin

  action AdminCustomersAction = liveUpdates do
    let search = Text.strip (paramOrDefault "" "search")
    page <- fetchCustomerPage search (paramOrDefault 1 "page")

    render IndexView {page, search}
  action AdminNewCustomerAction = render NewView {customer = newRecord}
  action AdminCreateCustomerAction =
    newRecord @User
      |> fillContact
      |> validateEmailIsUnused
      >>= ifValid \case
        Left customer -> render NewView {customer}
        Right customer -> do
          customer <- customer |> createRecord
          sendPasswordLink FirstAccess customer
          setSuccessMessage "Cliente cadastrado."
          redirectTo (AdminShowCustomerAction customer.id)
  action AdminShowCustomerAction {userId} = liveUpdates do
    customer <- fetchCustomer userId

    appointments <-
      query @Appointment
        |> filterWhere (#customerId, customer.id)
        |> orderByDesc #startsAt
        |> fetch
        >>= fetchDetails

    render ShowView {customer, appointments}
  action AdminEditCustomerAction {userId} = do
    customer <- fetchCustomer userId
    render EditView {customer}
  action AdminUpdateCustomerAction {userId} = do
    originalCustomer <- fetchCustomer userId

    originalCustomer
      |> fillContact
      |> requireEmailForSiteAccess
      |> validateEmailIsUnused
      >>= ifValid \case
        Left customer -> render EditView {customer}
        Right customer -> do
          customer <- customer |> discardLinksOfOldEmail originalCustomer |> updateRecord
          sendLinkToNewEmail originalCustomer customer
          setSuccessMessage "Dados do cliente salvos."
          redirectTo (AdminShowCustomerAction customer.id)
  action AdminSendAccessLinkAction {userId} = do
    user <- fetch userId

    if isJust user.email
      then do
        sendPasswordLink FirstAccess user
        setSuccessMessage ("Link de acesso enviado para " <> user.name <> ".")
      else setErrorMessage "Cadastre um e-mail antes de enviar o link de acesso."

    redirectBackWithFallback (pathTo AdminCustomersAction)

fetchCustomer :: (?modelContext :: ModelContext, ?request :: Request, ?respond :: Respond) => Id User -> IO User
fetchCustomer userId = do
  user <- fetch userId
  notFoundUnless (user.accessRole == Customer)
  pure user

requireEmailForSiteAccess :: User -> User
requireEmailForSiteAccess customer
  | hasPassword customer = requireEmail customer
  | otherwise = customer
