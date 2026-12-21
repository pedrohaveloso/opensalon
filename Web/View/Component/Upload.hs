module Web.View.Component.Upload where

import Web.View.Prelude

data GalleryImage = GalleryImage
  { imageUrl :: Text,
    description :: Text,
    deletePath :: Text
  }

acceptedImageTypes :: Text
acceptedImageTypes = "image/jpeg,image/png,image/webp"

renderImageGrid :: [GalleryImage] -> Html
renderImageGrid [] = [hsx|<p class="muted mb-5">Nenhuma imagem ainda.</p>|]
renderImageGrid images =
  [hsx|<ul class="mb-6 grid grid-cols-2 gap-4 sm:grid-cols-3">{forEach images renderImage}</ul>|]
  where
    renderImage image =
      [hsx|
        <li>
          <img src={image.imageUrl} alt={image.description} class="aspect-4/3 w-full rounded-field object-cover"/>
          <div class="mt-2">{actionButton image.deletePath "btn-surface btn-sm" "Remover"}</div>
        </li>
      |]

renderImageUpload :: Text -> Html -> Html
renderImageUpload path extraFields =
  [hsx|
    <form method="POST" action={path} enctype="multipart/form-data" class="grid gap-4">
      <div>
        <label for="images" class="field-label">Adicionar imagens</label>
        <input
          id="images"
          type="file"
          name="images"
          accept={acceptedImageTypes}
          multiple="multiple"
          required="required"
          class="file-input w-full max-w-md"
        />
        <p class="muted mt-1.5 text-sm">JPG, PNG ou WebP de até 5 MB cada.</p>
      </div>

      {extraFields}
      <div><button type="submit" class="btn btn-surface">Enviar imagens</button></div>
    </form>
  |]
