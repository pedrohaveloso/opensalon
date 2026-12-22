module Web.Controller.Services where

import Application.Booking.Details
import Application.Catalog
import Web.Controller.Prelude
import Web.View.Services.Index
import Web.View.Services.Show

instance Controller ServicesController where
  beforeAction = keepStaffInPanel

  action ServicesAction = liveUpdates do
    services <- fetchVisibleServices
    render IndexView {services}
  action ShowServiceAction {serviceId} = liveUpdates do
    service <- fetch serviceId
    notFoundWhen (service.status == Inactive)

    images <-
      query @ServiceImage
        |> filterWhere (#serviceId, service.id)
        |> orderByAsc #createdAt
        |> fetch

    professionalServices <- query @ProfessionalService |> filterWhere (#serviceId, service.id) |> fetch
    profiles <- fetchProfessionalProfiles

    let professionalNames =
          profiles
            |> filter (\profile -> profile.professional.isActive)
            |> filter (\profile -> profile.professional.id `elem` map (.professionalId) professionalServices)
            |> map (\profile -> profile.user.name)

    render ShowView {service, images, professionalNames}
