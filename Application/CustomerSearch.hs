module Application.CustomerSearch where

import Application.Helper.Format (onlyDigits)
import Application.Pagination
import qualified Data.List as List
import Generated.Types
import IHP.ControllerPrelude
import IHP.TypedSql (sqlQueryTyped, typedSql)

fetchCustomerPage :: (?modelContext :: ModelContext, ?request :: Request) => Text -> Int -> IO (ResultPage User)
fetchCustomerPage search number = do
  trackTableRead "users"
  loadPage number (searchCustomers search) fetchCustomersInOrder

fetchCustomersInOrder :: (?modelContext :: ModelContext) => [Id User] -> IO [User]
fetchCustomersInOrder customerIds = do
  customers <- query @User |> filterWhereIn (#id, customerIds) |> fetch
  pure (sortOn (\customer -> List.elemIndex customer.id customerIds) customers)

searchCustomers :: (?modelContext :: ModelContext) => Text -> Int -> IO [Match (Id User)]
searchCustomers search skipped = do
  let digits = onlyDigits search

  rows <-
    sqlQueryTyped
      [typedSql|
        SELECT users.id, COALESCE(COUNT(*) OVER (), 0) AS total
        FROM users
        WHERE users.access_role = 'customer'
          AND (
            strpos(lower(users.name COLLATE "und-x-icu"), lower(${search}::text COLLATE "und-x-icu")) > 0
            OR (${digits}::text <> '' AND strpos(users.phone, ${digits}::text) > 0)
          )
        ORDER BY users.name COLLATE "und-x-icu", users.id
        LIMIT ${itemsPerPage}::int
        OFFSET ${skipped}::int
      |]

  pure (map (\row -> Match {recordId = row.id, total = fromIntegral row.total}) rows)
