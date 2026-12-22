module Web.Controller.Admin.Services where

import Application.Catalog
import qualified Data.Text as Text
import Text.Read (readMaybe)
import Web.Controller.Prelude
import Web.View.Admin.Services.Edit
import Web.View.Admin.Services.Index
import Web.View.Admin.Services.New

instance Controller AdminServicesController where
  beforeAction = requireAdmin

  action AdminServicesAction = liveUpdates do
    services <- query @Service |> orderByAsc #name |> fetch >>= withImages
    render IndexView {services}
  action AdminNewServiceAction =
    render NewView {service = newRecord @Service |> set #durationInMinutes 60}
  action AdminCreateServiceAction =
    newRecord @Service
      |> fillService
      |> ifValid \case
        Left service -> render NewView {service}
        Right service -> do
          service <- service |> createRecord
          setSuccessMessage "Serviço criado."
          redirectTo (AdminEditServiceAction service.id)
  action AdminEditServiceAction {serviceId} = do
    service <- fetch serviceId
    images <- fetchImagesOf service
    render EditView {service, images}
  action AdminUpdateServiceAction {serviceId} = do
    service <- fetch serviceId
    images <- fetchImagesOf service

    service
      |> fillService
      |> ifValid \case
        Left service -> render EditView {service, images}
        Right service -> do
          _ <- service |> updateRecord
          setSuccessMessage "Serviço salvo."
          redirectTo AdminServicesAction
  action AdminCreateServiceImagesAction {serviceId} = do
    service <- fetch serviceId

    storeUploadedImages "images" "service_images" >>= \case
      NoImage -> setErrorMessage "Escolha pelo menos uma imagem."
      InvalidImage message -> setErrorMessage message
      StoredImages urls -> do
        forEach urls \imageUrl -> do
          newRecord @ServiceImage
            |> set #serviceId service.id
            |> set #imageUrl imageUrl
            |> createRecord
          pure ()

        setSuccessMessage "Fotos adicionadas."

    redirectTo (AdminEditServiceAction service.id)
  action AdminDeleteServiceImageAction {serviceImageId} = do
    image <- fetch serviceImageId
    deleteRecord image
    deleteStoredImage image.imageUrl

    setSuccessMessage "Foto removida."
    redirectTo (AdminEditServiceAction image.serviceId)

fetchImagesOf :: (?modelContext :: ModelContext) => Service -> IO [ServiceImage]
fetchImagesOf service =
  query @ServiceImage
    |> filterWhere (#serviceId, service.id)
    |> orderByAsc #createdAt
    |> fetch

fillService :: (?request :: Request) => Service -> Service
fillService service =
  service
    |> fill @'["description", "durationInMinutes", "status"]
    |> set #name (Text.strip (paramOrDefault "" "name"))
    |> fillPrice
    |> fillQuantity
    |> validateField #name isFilled
    |> validateField #name (hasAtMost maximumNameLength)
    |> validateField #description (hasAtMost maximumServiceDescriptionLength)
    |> validateField #durationInMinutes isPositive
    |> validateField #durationInMinutes (isAtMost maximumDurationInMinutes)

fillPrice :: (?request :: Request) => Service -> Service
fillPrice service = case parsePrice (paramOrDefault "" "priceInCents") of
  Just priceInCents -> service |> set #priceInCents priceInCents
  Nothing -> service |> attachFailure #priceInCents "Informe o preço, como 45,00."

fillQuantity :: (?request :: Request) => Service -> Service
fillQuantity service
  | Text.null submittedQuantity = service |> set #quantity Nothing
  | otherwise = case readMaybe (cs submittedQuantity) of
      Just quantity -> service |> set #quantity (Just quantity) |> validateField #quantity (validateMaybe isNotNegative) |> validateField #quantity (validateMaybe (isAtMost maximumQuantity))
      Nothing -> service |> attachFailure #quantity "Informe um número inteiro ou deixe em branco."
  where
    submittedQuantity = Text.strip (paramOrDefault "" "quantity")
