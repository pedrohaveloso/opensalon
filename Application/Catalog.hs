module Application.Catalog where

import Generated.Types
import IHP.ControllerPrelude

data CatalogService = CatalogService
  { service :: Service,
    images :: [ServiceImage]
  }

fetchVisibleServices :: (?modelContext :: ModelContext) => IO [CatalogService]
fetchVisibleServices =
  query @Service
    |> filterWhereNot (#status, Inactive)
    |> orderByAsc #name
    |> fetch
    >>= withImages

withImages :: (?modelContext :: ModelContext) => [Service] -> IO [CatalogService]
withImages services = do
  images <-
    query @ServiceImage
      |> filterWhereIn (#serviceId, map (.id) services)
      |> orderByAsc #createdAt
      |> fetch

  let withOwnImages service =
        CatalogService {service, images = filter (\image -> image.serviceId == service.id) images}

  pure (map withOwnImages services)
