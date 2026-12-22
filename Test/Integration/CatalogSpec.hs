module Test.Integration.CatalogSpec where

import Test.Integration.Support

tests :: SpecWith Scenario
tests = do
  describe "serviços no site" do
    scenario "esconde os serviços inativos" do
      _ <- registerService "Corte" 60 5000
      _ <- registerService "Escova" 60 5000 >>= updateRecord . set #status Unavailable
      hidden <- registerService "Progressiva" 60 5000 >>= updateRecord . set #status Inactive

      forEach [callAction HomeAction, callAction ServicesAction] \open -> do
        response <- open
        response `responseBodyShouldContain` "Corte"
        response `responseBodyShouldContain` "Escova"
        response `responseBodyShouldContain` "Indisponível no momento"
        response `responseBodyShouldNotContain` "Progressiva"

      details <- callAction (ShowServiceAction hidden.id)
      details `responseStatusShouldBe` status404

    scenario "avisa quando o serviço esgota" do
      service <- registerService "Corte" 60 5000 >>= updateRecord . set #quantity (Just 0)

      response <- callAction (ShowServiceAction service.id)

      response `responseBodyShouldContain` "Esgotado"
      response `responseBodyShouldContain` "Agendamento indisponível"

    scenario "não interpreta HTML digitado no cadastro" do
      _ <- registerService "<script>alert(1)</script>" 60 5000

      response <- callAction ServicesAction

      response `responseBodyShouldNotContain` "<script>alert(1)</script>"
