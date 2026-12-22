#!/usr/bin/env run-script
module Application.Script.LoadDemoData where

import Application.Demo.Loader
import Application.Script.Prelude
import qualified IHP.EnvVar as EnvVar

run :: Script
run = do
  password <- EnvVar.envOrDefault "DEMO_PASSWORD" "demonstracao"
  hasData <- salonHasData

  if hasData
    then putStrLn "O salão já tem dados cadastrados, rode esse comando em um banco vazio."
    else do
      loadDemoData password
      putStrLn "Dados de demonstração criados."
