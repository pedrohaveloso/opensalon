#!/usr/bin/env run-script
module Application.Script.CreateDefaultAdmin where

import Application.DefaultAdmin
import Application.Helper.Limits (minimumPasswordLength)
import Application.Script.Prelude
import qualified Data.Text as Text
import qualified IHP.EnvVar as EnvVar

run :: Script
run = do
  name <- EnvVar.envOrDefault "ADMIN_NAME" "Administração"
  email <- EnvVar.envOrDefault "ADMIN_EMAIL" "admin@opensalon.local"
  phone <- EnvVar.envOrDefault "ADMIN_PHONE" "0000000000"
  password <- EnvVar.env @Text "ADMIN_PASSWORD"

  when (Text.length password < minimumPasswordLength) do
    error ("ADMIN_PASSWORD precisa ter pelo menos " <> tshow minimumPasswordLength <> " caracteres.")

  createDefaultAdmin AdminCredentials {name, email, phone, password} >>= \case
    AdminCreated _ -> putStrLn ("Administrador criado: " <> email)
    AdminAlreadyExists _ -> putStrLn ("O administrador já existe: " <> email)
    EmailBelongsToAnotherUser _ -> error ("Esse e-mail já pertence a um cliente ou profissional: " <> email)
