module Test.Integration.CustomerSpec where

import Application.Clock (currentSalonDay)
import Test.Integration.Support

tests :: SpecWith Scenario
tests = do
  describe "acesso do cliente" do
    scenario "pede login para agendar" do
      response <- callAction NewAppointmentAction

      response `shouldRedirectTo` "/login"

    scenario "não mostra o agendamento de outra pessoa" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      _ <- registerProfessional "Ana" [haircut]
      owner <- registerCustomer "Bruna"
      stranger <- registerCustomer "Carla"
      monday <- mondayInTwoWeeks
      appointment <- book Confirmed owner [haircut] (atHour monday 9)

      forEach [ShowAppointmentAction appointment.id, EditAppointmentAction appointment.id, CancelAppointmentAction appointment.id] \action -> do
        response <- withUser stranger (callAction action)
        response `responseStatusShouldBe` status403

      (.status) <$> fetch appointment.id `shouldReturn` Confirmed

  describe "novo agendamento" do
    scenario "cria um pedido pendente" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      _ <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks

      response <- withUser customer (callActionWithParams CreateAppointmentAction (bookingParams [haircut] (atHour monday 10)))
      appointment <- query @Appointment |> fetchOne

      response `shouldRedirectTo` ("/appointment/" <> tshow appointment.id)
      appointment.status `shouldBe` AppointmentStatusPending
      appointment.customerId `shouldBe` customer.id
      appointment.startsAt `shouldBe` atHour monday 10

    scenario "ignora outro cliente informado no formulário" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      _ <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      stranger <- registerCustomer "Carla"
      monday <- mondayInTwoWeeks
      let params = ("customerId", idToParam stranger.id) : bookingParams [haircut] (atHour monday 10)

      _ <- withUser customer (callActionWithParams CreateAppointmentAction params)

      (.customerId) <$> (query @Appointment |> fetchOne) `shouldReturn` customer.id

    scenario "explica o que falta em pedidos incompletos" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      let submit params = withUser customer (callActionWithParams CreateAppointmentAction params)

      withoutService <- submit [("day", cs (tshow monday))]
      withoutService `responseBodyShouldContain` "Escolha pelo menos um serviço."

      withoutDay <- submit [("serviceIds", idToParam haircut.id)]
      withoutDay `responseBodyShouldContain` "Escolha o dia."

      withoutTime <- submit [("serviceIds", idToParam haircut.id), ("day", cs (tshow monday))]
      withoutTime `responseBodyShouldContain` "Escolha um horário."

      withInvalidValues <- submit [("serviceIds", "abc"), ("day", "amanhã"), ("startsAt", "cedo")]
      withInvalidValues `responseBodyShouldContain` "Escolha pelo menos um serviço."

      query @Appointment |> fetchCount >>= (`shouldBe` 0)

    scenario "recusa observações longas demais" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      _ <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      let params = ("notes", cs (concat (replicate 501 "a"))) : bookingParams [haircut] (atHour monday 10)

      response <- withUser customer (callActionWithParams CreateAppointmentAction params)

      response `responseBodyShouldContain` "Observações: use no máximo 500 caracteres."

  describe "sugestão da mesma semana" do
    scenario "sugere o dia do primeiro agendamento antes de concluir" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      _ <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      let thursday = addDays 3 monday
      _ <- book Confirmed customer [haircut] (atHour monday 9)

      response <- withUser customer (callActionWithParams CreateAppointmentAction (bookingParams [haircut] (atHour thursday 9)))

      response `responseBodyShouldContain` "Que tal fazer tudo no mesmo dia?"
      query @Appointment |> fetchCount >>= (`shouldBe` 1)

    scenario "deixa o cliente ignorar a sugestão" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      _ <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      let thursday = addDays 3 monday
      _ <- book Confirmed customer [haircut] (atHour monday 9)
      let params = ("seenSuggestion", cs (tshow monday)) : bookingParams [haircut] (atHour thursday 9)

      _ <- withUser customer (callActionWithParams CreateAppointmentAction params)

      query @Appointment |> fetchCount >>= (`shouldBe` 2)

  describe "alteração pelo cliente" do
    scenario "devolve o agendamento confirmado para pendente" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      _ <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      appointment <- book Confirmed customer [haircut] (atHour monday 9)

      _ <- withUser customer (callActionWithParams (UpdateAppointmentAction appointment.id) (bookingParams [haircut] (atHour monday 11)))
      changed <- fetch appointment.id

      changed.status `shouldBe` AppointmentStatusPending
      changed.startsAt `shouldBe` atHour monday 11

    scenario "bloqueia alterar e cancelar quando faltam menos de 2 dias" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      professional <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      today <- currentSalonDay
      monday <- mondayInTwoWeeks
      appointment <- createAppointmentOn customer haircut professional AppointmentServiceStatusPending (atHour (addDays 1 today) 9)

      _ <- withUser customer (callActionWithParams (UpdateAppointmentAction appointment.id) (bookingParams [haircut] (atHour monday 11)))
      _ <- withUser customer (callAction (CancelAppointmentAction appointment.id))
      unchanged <- fetch appointment.id

      unchanged.startsAt `shouldBe` atHour (addDays 1 today) 9
      unchanged.status `shouldBe` Confirmed

    scenario "permite cancelar exatamente 2 dias antes" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      professional <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      today <- currentSalonDay
      appointment <- createAppointmentOn customer haircut professional AppointmentServiceStatusPending (atHour (addDays 2 today) 9)

      _ <- withUser customer (callAction (CancelAppointmentAction appointment.id))

      (.status) <$> fetch appointment.id `shouldReturn` AppointmentStatusCancelled

  describe "histórico" do
    scenario "filtra pelo período escolhido" do
      haircut <- registerService "Corte" 60 5000
      coloring <- registerService "Coloração" 60 5000
      professional <- registerProfessional "Ana" [haircut, coloring]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      _ <- createAppointmentOn customer haircut professional Completed (atHour (addDays (-60) monday) 9)
      _ <- createAppointmentOn customer coloring professional Completed (atHour (addDays (-30) monday) 9)
      let day = cs (tshow (addDays (-30) monday))

      response <- withUser customer (callActionWithParams AppointmentsAction [("from", day), ("to", day)])

      response `responseBodyShouldContain` "Coloração"
      response `responseBodyShouldNotContain` "Corte"
