module Web.Routes where

import IHP.RouterPrelude
import Web.Types

[routes|webRoutes
GET  /                                                       WelcomeAction

GET  /login                                                  NewSessionAction
POST /login                                                  CreateSessionAction
POST /logout                                                 DeleteSessionAction

GET  /register                                               NewRegistrationAction
POST /register                                               CreateRegistrationAction

GET  /profile/edit                                           EditProfileAction
POST /profile/edit                                           UpdateProfileAction
|]
