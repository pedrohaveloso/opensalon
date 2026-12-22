module Web.Controller.Admin.Settings where

import Application.Salon (fetchSalonSettings)
import Application.Theme (isUsableBackground, isValidThemeColor)
import qualified Data.Text as Text
import Web.Controller.Prelude
import Web.View.Admin.Settings

instance Controller AdminSettingsController where
  beforeAction = requireAdmin

  action AdminEditSettingsAction = do
    settings <- fetchSalonSettings
    slides <- fetchSlides
    render SettingsView {settings, slides}
  action AdminUpdateSettingsAction = do
    originalSettings <- fetchSalonSettings
    slides <- fetchSlides
    logoUpload <- storeUploadedImages "logoUrl" "salon_settings"
    faviconUpload <- storeUploadedImages "faviconUrl" "salon_settings"

    originalSettings
      |> fillSettings
      |> applyLogo logoUpload
      |> applyFavicon faviconUpload
      |> ifValid \case
        Left settings ->
          render
            SettingsView
              { settings = settings |> set #logoUrl originalSettings.logoUrl |> set #faviconUrl originalSettings.faviconUrl,
                slides
              }
        Right settings -> do
          _ <- settings |> updateRecord

          when (settings.logoUrl /= originalSettings.logoUrl) do
            forEach originalSettings.logoUrl deleteStoredImage
          when (settings.faviconUrl /= originalSettings.faviconUrl) do
            forEach originalSettings.faviconUrl deleteStoredImage

          setSuccessMessage "Informações do site salvas."
          redirectTo AdminEditSettingsAction
  action AdminUpdateThemeAction = do
    originalSettings <- fetchSalonSettings

    originalSettings
      |> fillTheme
      |> ifValid \case
        Left settings -> do
          slides <- fetchSlides
          render SettingsView {settings, slides}
        Right settings -> do
          _ <- settings |> updateRecord
          setSuccessMessage "Cores do site salvas."
          redirectTo AdminEditSettingsAction
  action AdminCreateCarouselSlidesAction = do
    let description = Text.strip (paramOrDefault "" "description")

    case hasAtMost maximumSlideDescriptionLength description of
      Failure message -> setErrorMessage ("Descrição das imagens: " <> message)
      _ -> addSlides description

    redirectTo AdminEditSettingsAction
  action AdminDeleteCarouselSlideAction {carouselSlideId} = do
    slide <- fetch carouselSlideId
    deleteRecord slide
    deleteStoredImage slide.imageUrl

    setSuccessMessage "Imagem removida da página inicial."
    redirectTo AdminEditSettingsAction

addSlides :: (?modelContext :: ModelContext, ?request :: Request) => Text -> IO ()
addSlides description =
  storeUploadedImages "images" "carousel_slides" >>= \case
    NoImage -> setErrorMessage "Escolha pelo menos uma imagem."
    InvalidImage message -> setErrorMessage message
    StoredImages urls -> do
      forEach urls \imageUrl -> do
        newRecord @CarouselSlide
          |> set #imageUrl imageUrl
          |> set #description description
          |> createRecord
        pure ()

      setSuccessMessage "Imagens adicionadas à página inicial."

fillTheme :: (?request :: Request) => SalonSetting -> SalonSetting
fillTheme settings =
  settings
    |> fill @'["primaryColor", "accentColor", "backgroundColor"]
    |> validateField #primaryColor isThemeColor
    |> validateField #accentColor isThemeColor
    |> validateField #backgroundColor isBackgroundColor

isThemeColor :: Text -> ValidatorResult
isThemeColor color
  | isValidThemeColor color = Success
  | otherwise = Failure "Informe uma cor no formato #a3285a."

isBackgroundColor :: Text -> ValidatorResult
isBackgroundColor color
  | isUsableBackground color = Success
  | not (isValidThemeColor color) = isThemeColor color
  | otherwise = Failure "Escolha um fundo mais claro ou mais escuro."

fetchSlides :: (?modelContext :: ModelContext) => IO [CarouselSlide]
fetchSlides = query @CarouselSlide |> orderByAsc #createdAt |> fetch

fillSettings :: (?request :: Request) => SalonSetting -> SalonSetting
fillSettings settings =
  settings
    |> fill @'["description", "address", "changeDeadlineInDays"]
    |> set #salonName (Text.strip (paramOrDefault "" "salonName"))
    |> set #headline (Text.strip (paramOrDefault "" "headline"))
    |> set #phone (onlyDigits (paramOrDefault "" "phone"))
    |> validateField #salonName isFilled
    |> validateField #salonName (hasAtMost maximumSalonNameLength)
    |> validateField #headline isFilled
    |> validateField #headline (hasAtMost maximumHeadlineLength)
    |> validateField #description (hasAtMost maximumSiteDescriptionLength)
    |> validateField #address (hasAtMost maximumAddressLength)
    |> validateField #phone isValidPhone
    |> validateField #changeDeadlineInDays isNotNegative
    |> validateField #changeDeadlineInDays (isAtMost maximumDeadlineInDays)

applyLogo :: (?request :: Request) => ImageUpload -> SalonSetting -> SalonSetting
applyLogo upload settings = case upload of
  InvalidImage message -> settings |> attachFailure #logoUrl message
  StoredImages (url : _) -> settings |> set #logoUrl (Just url)
  _ | hasParam "removeLogo" -> settings |> set #logoUrl Nothing
  _ -> settings

applyFavicon :: (?request :: Request) => ImageUpload -> SalonSetting -> SalonSetting
applyFavicon upload settings = case upload of
  InvalidImage message -> settings |> attachFailure #faviconUrl message
  StoredImages (url : _) -> settings |> set #faviconUrl (Just url)
  _ | hasParam "removeFavicon" -> settings |> set #faviconUrl Nothing
  _ -> settings
