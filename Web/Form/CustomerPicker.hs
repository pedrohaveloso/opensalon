module Web.Form.CustomerPicker where

import Application.CustomerSearch
import Application.Pagination
import qualified Data.Text as Text
import Web.Controller.Prelude

data CustomerPicker = CustomerPicker
  { search :: Text,
    found :: [User],
    foundCount :: Int,
    chosen :: Maybe User
  }

maximumOfferedCustomers :: Int
maximumOfferedCustomers = 8

loadCustomerPicker :: (?modelContext :: ModelContext, ?request :: Request) => IO CustomerPicker
loadCustomerPicker = do
  let search = Text.strip (paramOrDefault "" "customerSearch")
  matches <- if Text.null search then pure [] else searchCustomers search 0
  found <- fetchCustomersInOrder (map (.recordId) (take maximumOfferedCustomers matches))
  chosen <- maybe (pure Nothing) fetchCustomer (submittedId "customerId")

  pure CustomerPicker {search, found, foundCount = maybe 0 (.total) (head matches), chosen}

offeredCustomers :: CustomerPicker -> [User]
offeredCustomers picker = chosenOutsideSearch <> picker.found
  where
    chosenOutsideSearch = filter (\customer -> customer.id `notElem` map (.id) picker.found) (maybeToList picker.chosen)

fetchCustomer :: (?modelContext :: ModelContext) => Id User -> IO (Maybe User)
fetchCustomer customerId =
  query @User
    |> filterWhere (#id, customerId)
    |> filterWhere (#accessRole, Customer)
    |> fetchOneOrNothing
