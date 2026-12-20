module Web.FrontController where

import Application.Salon (fetchSalonSettings)
import IHP.RouterPrelude
import Web.Controller.Prelude
import Web.Controller.Profile ()
import Web.Controller.Registrations ()
import Web.Controller.Sessions ()
import Web.Controller.Static ()
import Web.View.Layout

instance FrontController WebApplication where
  controllers = webRoutes

instance InitControllerContext WebApplication where
  initContext = do
    settings <- fetchSalonSettings

    let site = SiteContext {settings}
    setLayout (siteLayout site)
