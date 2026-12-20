module Web.Types where

import Generated.Types
import IHP.LoginSupport.Types
import IHP.ModelSupport
import IHP.Prelude

data WebApplication = WebApplication deriving (Eq, Show)

type instance CurrentUserRecord = User

instance HasNewSessionUrl User where
  newSessionUrl _ = "/login"

data HomeController
  = HomeAction
  deriving (Eq, Show, Data)

data ServicesController
  = ServicesAction
  | ShowServiceAction {serviceId :: !(Id Service)}
  deriving (Eq, Show, Data)

data SessionsController
  = NewSessionAction
  | CreateSessionAction
  | DeleteSessionAction
  deriving (Eq, Show, Data)

data RegistrationsController
  = NewRegistrationAction
  | CreateRegistrationAction
  deriving (Eq, Show, Data)

data ProfileController
  = EditProfileAction
  | UpdateProfileAction
  deriving (Eq, Show, Data)
