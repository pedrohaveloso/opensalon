module Web.FrontController where

import Application.Salon (fetchSalonSettings)
import IHP.RouterPrelude
import Web.Controller.Admin.BusinessHours ()
import Web.Controller.Admin.Closures ()
import Web.Controller.Admin.Customers ()
import Web.Controller.Admin.Professionals ()
import Web.Controller.Admin.Services ()
import Web.Controller.Admin.Settings ()
import Web.Controller.Appointments ()
import Web.Controller.Home ()
import Web.Controller.Prelude
import Web.Controller.Profile ()
import Web.Controller.Registrations ()
import Web.Controller.Services ()
import Web.Controller.Sessions ()
import Web.View.Layout

instance FrontController WebApplication where
  controllers = webRoutes

instance InitControllerContext WebApplication where
  initContext = do
    settings <- fetchSalonSettings

    let site = SiteContext {settings}
    setLayout (if isPanelRequest then panelLayout site else siteLayout site)
