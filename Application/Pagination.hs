module Application.Pagination where

import IHP.Prelude

data ResultPage item = ResultPage
  { items :: [item],
    number :: Int,
    count :: Int
  }

data Match recordId = Match
  { recordId :: recordId,
    total :: Int
  }

itemsPerPage :: Int
itemsPerPage = 25

loadPage :: Int -> (Int -> IO [Match recordId]) -> ([recordId] -> IO [item]) -> IO (ResultPage item)
loadPage requestedNumber searchFrom fetchItems = do
  let number = max 1 requestedNumber
  matches <- searchFrom ((number - 1) * itemsPerPage)

  if null matches && number > 1
    then loadPage 1 searchFrom fetchItems
    else do
      items <- fetchItems (map (.recordId) matches)

      let total = maybe 0 (.total) (head matches)
      let count = max 1 ((total + itemsPerPage - 1) `div` itemsPerPage)

      pure ResultPage {items, number, count}
