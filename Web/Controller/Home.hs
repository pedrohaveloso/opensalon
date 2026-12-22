module Web.Controller.Home where

import Application.Catalog
import Application.Salon (fetchSalonSettings)
import Web.Controller.Prelude
import Web.View.Home.Index

instance Controller HomeController where
  beforeAction = keepStaffInPanel

  action HomeAction = liveUpdates do
    settings <- fetchSalonSettings
    slides <- query @CarouselSlide |> orderByAsc #createdAt |> fetch
    services <- fetchVisibleServices
    businessHours <- query @BusinessHour |> orderByAsc #weekday |> fetch

    render IndexView {settings, slides, services, businessHours}
