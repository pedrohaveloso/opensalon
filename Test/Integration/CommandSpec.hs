module Test.Integration.CommandSpec where

import Application.Booking.Conflicts
import Application.DefaultAdmin
import Application.Demo.Data (demoAppointments, demoServices)
import Application.Demo.Loader
import Test.Integration.Support

credentials :: AdminCredentials
credentials =
  AdminCredentials {name = "Administração", email = "Admin@Exemplo.com", phone = "1434567890", password = "senha-inicial"}

tests :: SpecWith Scenario
tests = do
  describe "comando do administrador padrão" do
    scenario "não recria o administrador que já existe" do
      AdminCreated admin <- createDefaultAdmin credentials
      AdminAlreadyExists existing <- createDefaultAdmin credentials {password = "outra-senha"}

      existing.id `shouldBe` admin.id
      existing.accessRole `shouldBe` Admin
      verifyPassword existing "senha-inicial" `shouldBe` True

    scenario "não transforma um cliente em administrador" do
      customer <- registerCustomer "Admin"

      EmailBelongsToAnotherUser owner <- createDefaultAdmin credentials

      owner.id `shouldBe` customer.id
      (.accessRole) <$> fetch customer.id `shouldReturn` Customer

  describe "comando de demonstração" do
    scenario "cria todos os dados sem conflitos de horário" do
      let ?context = ?request
      salonHasData `shouldReturn` False

      loadDemoData "demonstracao"

      salonHasData `shouldReturn` True
      query @Service |> fetchCount >>= (`shouldBe` length demoServices)
      query @Appointment |> fetchCount >>= (`shouldBe` length demoAppointments)
      fetchConflictingAppointmentIds `shouldReturn` []
