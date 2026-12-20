module Web.FrontController where

import Application.Salon (fetchSalonSettings)
import IHP.RouterPrelude
import Web.Controller.Prelude
import Web.Controller.Static ()
import Web.View.Layout

instance FrontController WebApplication where
  controllers = [startPage WelcomeAction]

instance InitControllerContext WebApplication where
  initContext = do
    settings <- fetchSalonSettings
    setLayout (siteLayout SiteContext {settings})
