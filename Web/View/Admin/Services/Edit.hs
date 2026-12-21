module Web.View.Admin.Services.Edit where

import Web.View.Component.ServiceForm
import Web.View.Component.Upload
import Web.View.Prelude

data EditView = EditView
  { service :: Service,
    images :: [ServiceImage]
  }

instance View EditView where
  beforeRender _ = setTitle "Editar serviço"

  html EditView {service, images} =
    [hsx|
      {backLink (pathTo AdminServicesAction) "Serviços"}
      {pageHeader "Editar serviço" mempty}

      <div class="grid gap-6">
        {renderServiceForm (pathTo (AdminUpdateServiceAction service.id)) "Salvar serviço" service}

        <section class="panel">
          <h2 class="section-title mb-4">Fotos</h2>
          {renderImageGrid (map galleryImage images)}
          {renderImageUpload (pathTo (AdminCreateServiceImagesAction service.id)) mempty}
        </section>
      </div>
    |]
    where
      galleryImage image =
        GalleryImage
          { imageUrl = image.imageUrl,
            description = "Foto de " <> service.name,
            deletePath = pathTo (AdminDeleteServiceImageAction image.id)
          }
