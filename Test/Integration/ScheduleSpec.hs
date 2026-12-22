module Test.Integration.ScheduleSpec where

import Test.Integration.Support

staffUserOf :: (?modelContext :: ModelContext) => Professional -> IO User
staffUserOf professional = fetch professional.userId

tests :: SpecWith Scenario
tests = do
  describe "agenda do profissional" do
    scenario "mostra só os próprios atendimentos" do
      haircut <- registerService "Corte" 60 5000
      ana <- registerProfessional "Ana" [haircut]
      clara <- registerProfessional "Clara" [haircut]
      ownCustomer <- registerCustomer "Bruna"
      otherCustomer <- registerCustomer "Zuleica"
      monday <- mondayInTwoWeeks
      _ <- createAppointmentOn ownCustomer haircut ana AppointmentServiceStatusPending (atHour monday 9)
      _ <- createAppointmentOn otherCustomer haircut clara AppointmentServiceStatusPending (atHour monday 9)
      user <- staffUserOf ana

      response <- withUser user (callActionWithParams ScheduleAction [("week", cs (tshow monday))])

      response `responseBodyShouldContain` "Bruna"
      response `responseBodyShouldNotContain` "Zuleica"

    scenario "atualiza o status dos próprios serviços" do
      haircut <- registerService "Corte" 60 5000
      ana <- registerProfessional "Ana" [haircut]
      clara <- registerProfessional "Clara" [haircut]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      appointment <- createAppointmentOn customer haircut ana AppointmentServiceStatusPending (atHour monday 9)
      [service] <- servicesOf appointment
      anaUser <- staffUserOf ana
      claraUser <- staffUserOf clara
      let update user status = withUser user (callActionWithParams (UpdateScheduledServiceAction service.id) [("status", status)])

      byStranger <- update claraUser "completed"
      byStranger `responseStatusShouldBe` status403

      cancelling <- update anaUser "cancelled"
      cancelling `responseStatusShouldBe` status403

      _ <- update anaUser "completed"
      (.status) <$> fetch service.id `shouldReturn` Completed

    scenario "exige confirmação antes de atualizar os serviços" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      ana <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      appointment <- book AppointmentStatusPending customer [haircut] (atHour monday 9)
      [service] <- servicesOf appointment
      user <- staffUserOf ana

      _ <- withUser user (callActionWithParams (UpdateScheduledServiceAction service.id) [("status", "completed")])

      (.status) <$> fetch service.id `shouldReturn` AppointmentServiceStatusPending

    scenario "fecha a agenda do profissional desativado" do
      haircut <- registerService "Corte" 60 5000
      ana <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      appointment <- createAppointmentOn customer haircut ana AppointmentServiceStatusPending (atHour monday 9)
      [service] <- servicesOf appointment
      user <- staffUserOf ana
      _ <- ana |> set #isActive False |> updateRecord

      response <- withUser user (callActionWithParams ScheduleAction [("week", cs (tshow monday))])
      update <- withUser user (callActionWithParams (UpdateScheduledServiceAction service.id) [("status", "completed")])

      response `shouldRedirectTo` "/profile/edit"
      response `responseBodyShouldNotContain` "Bruna"
      update `shouldRedirectTo` "/profile/edit"
      (.status) <$> fetch service.id `shouldReturn` AppointmentServiceStatusPending

    scenario "leva o administrador desativado como profissional de volta ao painel" do
      admin <- registerAdmin
      _ <- newRecord @Professional |> set #userId admin.id |> set #isActive False |> createRecord

      schedule <- withUser admin (callAction ScheduleAction)
      dashboard <- withUser admin (callAction AdminDashboardAction)

      schedule `shouldRedirectTo` "/admin"
      dashboard `responseStatusShouldBe` status200

    scenario "não abre para clientes" do
      customer <- registerCustomer "Bruna"

      response <- withUser customer (callAction ScheduleAction)

      response `responseStatusShouldBe` status403
