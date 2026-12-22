module Web.View.Admin.Settings where

import Application.Theme
import Web.View.Component.Account (maskedPhone)
import Web.View.Component.Upload
import Web.View.Prelude

data SettingsView = SettingsView
  { settings :: SalonSetting,
    slides :: [CarouselSlide]
  }

instance View SettingsView where
  beforeRender _ = setTitle "Site"

  html SettingsView {settings, slides} =
    [hsx|
      {pageHeader "Site do salão" viewSiteLink}

      <div class="grid gap-6">
        {renderInformationForm settings}

        <section class="panel">
          <h2 class="section-title">Cores</h2>
          <ul class="mb-6 grid grid-cols-2 gap-3 sm:grid-cols-3">{forEach themePresets (renderPreset settings)}</ul>
          {renderThemeForm settings}
        </section>

        <section class="panel">
          <h2 class="section-title">Imagens da página inicial</h2>
          {renderImageGrid (map galleryImage slides)}
          {renderImageUpload (pathTo AdminCreateCarouselSlidesAction) descriptionField}
        </section>
      </div>
    |]
    where
      viewSiteLink = [hsx|<a href="/" class="btn btn-surface">Ver site</a>|]

      galleryImage slide =
        GalleryImage
          { imageUrl = slide.imageUrl,
            description = slide.description,
            deletePath = pathTo (AdminDeleteCarouselSlideAction slide.id)
          }

      descriptionField =
        [hsx|
          <div>
            <label for="slide-description" class="field-label">Descrição</label>
            <input
              id="slide-description"
              type="text"
              name="description"
              maxlength={tshow maximumSlideDescriptionLength}
              class="input w-full max-w-md"
            />
          </div>
        |]

renderInformationForm :: SalonSetting -> Html
renderInformationForm settings =
  formFor'
    settings
    (pathTo AdminUpdateSettingsAction)
    [hsx|
      <div class="panel grid gap-4">
        <h2 class="section-title">Informações</h2>
        {limitedField (textField #salonName) "Nome do salão" maximumSalonNameLength}
        {limitedField (textField #headline) "Frase principal da página inicial" maximumHeadlineLength}
        {limitedField (textareaField #description) "Texto de apresentação" maximumSiteDescriptionLength}
        {phoneField}
        {limitedField (textField #address) "Endereço" maximumAddressLength}
        {deadlineField}

        {forEach settings.logoUrl (renderCurrentImage "Logo atual" "removeLogo" "Remover logo")}
        {imageField (fileField #logoUrl) "Logo"}

        {forEach settings.faviconUrl (renderCurrentImage "Favicon atual" "removeFavicon" "Remover favicon")}
        {imageField (fileField #faviconUrl) "Favicon (ícone da aba do navegador)"}

        <div>{submitButton {label = "Salvar informações"}}</div>
      </div>
    |]
  where
    limitedField :: FormField -> Text -> Int -> FormField
    limitedField field label maximumLength =
      field {fieldLabel = label, additionalAttributes = [("maxlength", tshow maximumLength)]}

    phoneField :: (?formContext :: FormContext SalonSetting) => FormField
    phoneField = (maskedPhone (textField #phone)) {placeholder = "(14) 3456-7890"}

    deadlineField :: (?formContext :: FormContext SalonSetting) => FormField
    deadlineField =
      (numberField #changeDeadlineInDays)
        { fieldLabel = "Prazo para o cliente alterar pelo site (dias antes)",
          required = True,
          additionalAttributes = [("min", "0"), ("max", tshow maximumDeadlineInDays)]
        }

    imageField :: FormField -> Text -> FormField
    imageField field label =
      field
        { fieldLabel = label,
          helpText = "JPG, PNG ou WebP de até 5 MB.",
          additionalAttributes = [("accept", acceptedImageTypes)]
        }

renderCurrentImage :: Text -> Text -> Text -> Text -> Html
renderCurrentImage description removalField removalLabel imageUrl =
  [hsx|
    <div class="flex flex-wrap items-center gap-5">
      <img src={imageUrl} alt={description} class="h-16 w-auto"/>
      <label class="flex min-h-11 items-center gap-3">
        <input type="checkbox" name={removalField} class="checkbox checkbox-primary"/>
        {removalLabel}
      </label>
    </div>
  |]

renderPreset :: SalonSetting -> ThemePreset -> Html
renderPreset settings preset =
  [hsx|
    <li>
      <form method="POST" action={AdminUpdateThemeAction}>
        <input type="hidden" name="primaryColor" value={preset.primaryColor}/>
        <input type="hidden" name="accentColor" value={preset.accentColor}/>
        <input type="hidden" name="backgroundColor" value={preset.backgroundColor}/>

        <button type="submit" class={"choice w-full " <> selectedClass} aria-pressed={pressedState}>
          <span class="flex overflow-hidden rounded-selector border border-base-300">
            {forEach [preset.primaryColor, preset.accentColor, preset.backgroundColor] renderSwatch}
          </span>
          {preset.name}
        </button>
      </form>
    </li>
  |]
  where
    isInUse = isPresetInUse settings preset

    selectedClass :: Text
    selectedClass = if isInUse then "border-brand font-semibold" else ""

    pressedState :: Text
    pressedState = if isInUse then "true" else "false"

    renderSwatch color = [hsx|<span class="size-6" style={"background: " <> color}></span>|]

renderThemeForm :: SalonSetting -> Html
renderThemeForm settings =
  formFor'
    settings
    (pathTo AdminUpdateThemeAction)
    [hsx|
      <div class="grid gap-4 border-t border-base-300 pt-5 sm:grid-cols-3">
        {themeColorField (colorField #primaryColor) "Principal" "Botões e links."}
        {themeColorField (colorField #accentColor) "Destaque" "Avisos e sugestões."}
        {themeColorField (colorField #backgroundColor) "Fundo" "Bem claro ou bem escuro."}
      </div>

      <div class="mt-4">{submitButton {label = "Salvar cores"}}</div>
    |]
  where
    themeColorField :: FormField -> Text -> Text -> FormField
    themeColorField field label help =
      field {fieldLabel = label, helpText = help, fieldClass = "h-12 p-1"}
