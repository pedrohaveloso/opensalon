#!/usr/bin/env run-script
module Application.Script.LoadDemoData where

import Application.Demo.Loader
import Application.Script.Prelude
import qualified IHP.EnvVar as EnvVar

run :: Script
run = do
  password <- EnvVar.envOrDefault "DEMO_PASSWORD" "demonstracao"
  hasData <- salonHasData

  when hasData do
    error "O salão já tem dados cadastrados, rode esse comando em um banco vazio."

  loadDemoData password
  putStrLn "Dados de demonstração criados."
