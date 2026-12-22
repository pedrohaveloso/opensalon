module Test.Integration.AdminSpec where

import Application.Account (hasPassword)
import Application.Booking.Details
import Application.Booking.Period
import Application.Booking.Search
import Application.CustomerSearch
import Application.Pagination
import Application.Salon (fetchSalonSettings)
import Application.Theme (defaultPreset, isPresetInUse)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.Environment (getEnv)
import Test.Integration.Support

serviceParams :: [(ByteString, ByteString)]
serviceParams =
  [ ("name", "Corte"),
    ("description", "Corte com lavagem"),
    ("priceInCents", "1.250,90"),
    ("durationInMinutes", "45"),
    ("quantity", ""),
    ("status", "active")
  ]

settingsParams :: [(ByteString, ByteString)]
settingsParams =
  [ ("salonName", "Studio Leila"),
    ("headline", "Seu cabelo em boas maos"),
    ("description", "Atendimento todos os dias"),
    ("phone", "(14) 3456-7890"),
    ("address", "Rua das Flores, 10"),
    ("changeDeadlineInDays", "3")
  ]

override :: ByteString -> ByteString -> [(ByteString, ByteString)] -> [(ByteString, ByteString)]
override name value params = (name, value) : filter (\(field, _) -> field /= name) params

tests :: SpecWith Scenario
tests = do
  describe "permissões" do
    scenario "bloqueia clientes e profissionais em toda a administração" do
      customer <- registerCustomer "Bruna"
      _ <- registerProfessional "Ana" []
      staff <- query @User |> filterWhere (#accessRole, Staff) |> fetchOne

      forEach [customer, staff] \user -> do
        responses <-
          sequence
            [ withUser user (callAction AdminDashboardAction),
              withUser user (callAction AdminAppointmentsAction),
              withUser user (callAction AdminCustomersAction),
              withUser user (callAction AdminServicesAction),
              withUser user (callAction AdminProfessionalsAction),
              withUser user (callAction AdminEditBusinessHoursAction),
              withUser user (callAction AdminClosuresAction),
              withUser user (callAction AdminWeeklyReportAction),
              withUser user (callAction AdminEditSettingsAction)
            ]
        forEach responses (`responseStatusShouldBe` status403)

    scenario "não deixa a equipe agendar pelo site" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      admin <- registerAdmin
      ana <- registerProfessional "Ana" [haircut]
      staff <- fetch ana.userId
      monday <- mondayInTwoWeeks

      forEach [(admin, "/admin"), (staff, "/schedule")] \(user, home) -> do
        list <- withUser user (callAction AppointmentsAction)
        form <- withUser user (callAction NewAppointmentAction)
        submission <- withUser user (callActionWithParams CreateAppointmentAction (bookingParams [haircut] (atHour monday 9)))
        forEach [list, form, submission] (`shouldRedirectTo` home)

      query @Appointment |> fetchCount >>= (`shouldBe` 0)

    scenario "esconde a opção de agendar do administrador" do
      haircut <- registerService "Corte" 60 5000
      admin <- registerAdmin
      staff <- registerProfessional "Ana" [haircut] >>= fetch . (.userId)
      customer <- registerCustomer "Bruna"
      let visitSiteAs user =
            sequence
              [ withUser user (callAction HomeAction),
                withUser user (callAction ServicesAction),
                withUser user (callAction (ShowServiceAction haircut.id))
              ]

      visitSiteAs admin >>= \pages -> forEach pages \page -> do
        page `responseStatusShouldBe` status200
        page `responseBodyShouldNotContain` "/appointment/new"
      visitSiteAs customer >>= \pages -> forEach pages (`responseBodyShouldContain` "/appointment/new")
      visitSiteAs staff >>= \pages -> forEach pages (`shouldRedirectTo` "/schedule")

    scenario "abre meus dados no painel para a equipe" do
      admin <- registerAdmin
      staff <- registerProfessional "Ana" [] >>= fetch . (.userId)
      customer <- registerCustomer "Bruna"
      let openProfileAs user = visiting "/profile/edit" (withUser user (callAction EditProfileAction))

      forEach [admin, staff] \user -> do
        page <- openProfileAs user
        page `responseBodyShouldContain` "aria-label=\"Painel\""
        page `responseBodyShouldNotContain` "aria-label=\"Principal\""

      page <- openProfileAs customer
      page `responseBodyShouldContain` "aria-label=\"Principal\""

    scenario "pede login para quem não entrou" do
      response <- callAction AdminDashboardAction

      response `shouldRedirectTo` "/login"

    scenario "abre as páginas do administrador com o banco vazio" do
      admin <- registerAdmin

      responses <-
        sequence
          [ withUser admin (callAction AdminDashboardAction),
            withUser admin (callAction AdminAppointmentsAction),
            withUser admin (callAction AdminNewAppointmentAction),
            withUser admin (callAction AdminCustomersAction),
            withUser admin (callAction AdminNewCustomerAction),
            withUser admin (callAction AdminServicesAction),
            withUser admin (callAction AdminNewServiceAction),
            withUser admin (callAction AdminProfessionalsAction),
            withUser admin (callAction AdminNewProfessionalAction),
            withUser admin (callAction AdminEditBusinessHoursAction),
            withUser admin (callAction AdminClosuresAction),
            withUser admin (callAction AdminNewClosureAction),
            withUser admin (callAction AdminWeeklyReportAction),
            withUser admin (callAction AdminEditSettingsAction)
          ]
      forEach responses (`responseStatusShouldBe` status200)

  describe "agendamentos" do
    scenario "cria um agendamento confirmado para o cliente" do
      openSalonEveryDay
      admin <- registerAdmin
      haircut <- registerService "Corte" 60 5000
      _ <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      let params = ("customerId", idToParam customer.id) : bookingParams [haircut] (atHour monday 9)

      _ <- withUser admin (callActionWithParams AdminCreateAppointmentAction params)
      appointment <- query @Appointment |> fetchOne

      appointment.status `shouldBe` Confirmed
      appointment.customerId `shouldBe` customer.id

    scenario "busca o cliente por nome ou telefone" do
      admin <- registerAdmin
      _ <- registerCustomer "Bruna"
      _ <- registerCustomer "Renan" >>= updateRecord . set #phone "11900000000"
      let formFor params = withUser admin (callActionWithParams AdminNewAppointmentAction params)

      withoutSearch <- formFor []
      byName <- formFor [("customerSearch", " brun ")]
      byPhone <- formFor [("customerSearch", "(11) 90000")]
      withoutMatch <- formFor [("customerSearch", "Zuleica")]

      forEach ["Bruna", "Renan"] (withoutSearch `responseBodyShouldNotContain`)
      byName `responseBodyShouldContain` "Bruna"
      byName `responseBodyShouldNotContain` "Renan"
      byPhone `responseBodyShouldContain` "Renan"
      byPhone `responseBodyShouldNotContain` "Bruna"
      withoutMatch `responseBodyShouldContain` "Nenhum cliente encontrado"

    scenario "mantém o cliente escolhido durante outra busca" do
      admin <- registerAdmin
      customer <- registerCustomer "Bruna"
      _ <- registerCustomer "Renan"

      response <- withUser admin (callActionWithParams AdminNewAppointmentAction [("customerId", idToParam customer.id), ("customerSearch", "Renan")])

      response `responseBodyShouldContain` "Bruna"
      response `responseBodyShouldContain` "Renan"

    scenario "limita os clientes mostrados na busca" do
      admin <- registerAdmin
      forEach [1 .. 10 :: Int] \number -> do
        _ <- newRecord @User |> set #name ("Cliente " <> Text.justifyRight 2 '0' (tshow number)) |> set #phone "1434567890" |> createRecord
        pure ()

      response <- withUser admin (callActionWithParams AdminNewAppointmentAction [("customerSearch", "cliente")])

      response `responseBodyShouldContain` "Cliente 08"
      response `responseBodyShouldNotContain` "Cliente 09"
      response `responseBodyShouldContain` "Há mais 2 na busca"

    scenario "não agenda para quem não é cliente" do
      openSalonEveryDay
      admin <- registerAdmin
      haircut <- registerService "Corte" 60 5000
      professional <- registerProfessional "Ana" [haircut]
      monday <- mondayInTwoWeeks
      let params = ("customerId", idToParam professional.userId) : bookingParams [haircut] (atHour monday 9)

      response <- withUser admin (callActionWithParams AdminCreateAppointmentAction params)

      response `responseBodyShouldContain` "Escolha o cliente."
      query @Appointment |> fetchCount >>= (`shouldBe` 0)

    scenario "deixa o salão alterar fora do prazo" do
      openSalonEveryDay
      admin <- registerAdmin
      haircut <- registerService "Corte" 60 5000
      professional <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      appointment <- createAppointmentOn customer haircut professional AppointmentServiceStatusPending (atHour (addDays (-13) monday) 9)

      _ <- withUser admin (callActionWithParams (AdminUpdateAppointmentAction appointment.id) (bookingParams [haircut] (atHour monday 11)))
      changed <- fetch appointment.id

      changed.startsAt `shouldBe` atHour monday 11
      changed.status `shouldBe` Confirmed

    scenario "confirma apenas agendamentos pendentes" do
      openSalonEveryDay
      admin <- registerAdmin
      haircut <- registerService "Corte" 60 5000
      _ <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      appointment <- book AppointmentStatusPending customer [haircut] (atHour monday 9)

      _ <- withUser admin (callAction (AdminConfirmAppointmentAction appointment.id))
      (.status) <$> fetch appointment.id `shouldReturn` Confirmed

      _ <- withUser admin (callAction (AdminCancelAppointmentAction appointment.id))
      _ <- withUser admin (callAction (AdminConfirmAppointmentAction appointment.id))
      (.status) <$> fetch appointment.id `shouldReturn` AppointmentStatusCancelled

    scenario "filtra por situação, cliente e profissional" do
      openSalonEveryDay
      admin <- registerAdmin
      haircut <- registerService "Corte" 60 5000
      _ <- registerProfessional "Ana" [haircut]
      other <- registerProfessional "Clara" []
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      _ <- book Confirmed customer [haircut] (atHour monday 9)
      let search params = withUser admin (callActionWithParams AdminAppointmentsAction params)
      let emptyMessage = "Nenhum agendamento encontrado"

      found <- search [("status", "confirmed"), ("search", "bru")]
      found `responseBodyShouldNotContain` emptyMessage

      forEach [("status", "pending"), ("search", "zuleica"), ("professionalId", idToParam other.id), ("conflict", "1")] \params -> do
        response <- search [params]
        response `responseBodyShouldContain` emptyMessage

    scenario "encontra agendamentos por cliente ou período" do
      admin <- registerAdmin
      haircut <- registerService "Corte" 60 5000
      professional <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Patrícia"
      monday <- mondayInTwoWeeks
      _ <- createAppointmentOn customer haircut professional AppointmentServiceStatusPending (atHour monday 9)
      let search params = withUser admin (callActionWithParams AdminAppointmentsAction params)

      forEach [[("search", cs ("PATRÍCIA" :: Text))], [("search", "99123-4567")], [("from", cs (tshow monday)), ("to", cs (tshow monday))]] \params -> do
        response <- search params
        response `responseBodyShouldContain` "Patrícia"

      forEach [[("search", "%")], [("from", cs (tshow (addDays 1 monday)))], [("to", cs (tshow (addDays (-1) monday)))]] \params -> do
        response <- search params
        response `responseBodyShouldNotContain` "Patrícia"

    scenario "mostra os agendamentos mais novos primeiro" do
      _ <- registerAdmin
      haircut <- registerService "Corte" 60 5000
      professional <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      forEach [0 .. 29] \offset -> do
        _ <- createAppointmentOn customer haircut professional Completed (atHour (addDays (negate offset) monday) 9)
        pure ()

      let filters = AppointmentFilters {period = Period {firstDay = Nothing, lastDay = Nothing}, status = Nothing, professionalId = Nothing, search = "", onlyConflicts = False}
      let daysOf page = map (\details -> details.appointment.startsAt.localDay) page.items

      firstPage <- fetchAppointmentPage filters [] 1
      secondPage <- fetchAppointmentPage filters [] 2
      beyondTheEnd <- fetchAppointmentPage filters [] 9

      (firstPage.number, firstPage.count) `shouldBe` (1, 2)
      daysOf firstPage `shouldBe` map (\offset -> addDays (negate offset) monday) [0 .. 24]
      daysOf secondPage `shouldBe` map (\offset -> addDays (negate offset) monday) [25 .. 29]
      beyondTheEnd.number `shouldBe` 1

    scenario "mostra em que página a lista está" do
      admin <- registerAdmin
      haircut <- registerService "Corte" 60 5000
      professional <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      forEach [0 .. 29] \offset -> do
        _ <- createAppointmentOn customer haircut professional Completed (atHour (addDays (negate offset) monday) 9)
        pure ()

      response <- withUser admin (callActionWithParams AdminAppointmentsAction [("search", "bruna")])

      response `responseBodyShouldContain` "Página 1 de 2"

  describe "serviços" do
    scenario "cria um serviço sem limite de quantidade" do
      admin <- registerAdmin

      _ <- withUser admin (callActionWithParams AdminCreateServiceAction serviceParams)
      service <- query @Service |> fetchOne

      service.priceInCents `shouldBe` 125090
      service.durationInMinutes `shouldBe` 45
      service.quantity `shouldBe` Nothing

    scenario "recusa valores inválidos" do
      admin <- registerAdmin
      let refusals =
            [ ("name", "", "Preencha esse campo."),
              ("name", cs (concat (replicate 121 "a")), "Use no máximo 120 caracteres."),
              ("description", cs (concat (replicate 2001 "a")), "Use no máximo 2000 caracteres."),
              ("priceInCents", "grátis", "Informe o preço, como 45,00."),
              ("durationInMinutes", "0", "Informe um número maior que zero."),
              ("durationInMinutes", "721", "Informe um número até 720."),
              ("quantity", "-1", "Informe zero ou um número maior."),
              ("quantity", "muitos", "Informe um número inteiro ou deixe em branco.")
            ]

      forEach refusals \(field, value, message) -> do
        response <- withUser admin (callActionWithParams AdminCreateServiceAction (override field value serviceParams))
        response `responseBodyShouldContain` message

      query @Service |> fetchCount >>= (`shouldBe` 0)

    scenario "apaga o arquivo da foto removida" do
      admin <- registerAdmin
      haircut <- registerService "Corte" 60 5000
      storageDirectory <- getEnv "IHP_STORAGE_DIR"
      let photo = storageDirectory <> "service_images/foto"
      createDirectoryIfMissing True (storageDirectory <> "service_images")
      Text.writeFile photo "foto"
      image <- newRecord @ServiceImage |> set #serviceId haircut.id |> set #imageUrl "/service_images/foto" |> createRecord

      _ <- withUser admin (callAction (AdminDeleteServiceImageAction image.id))

      doesFileExist photo `shouldReturn` False

  describe "clientes" do
    scenario "cadastra sem e-mail quem só liga para o salão" do
      admin <- registerAdmin

      _ <- withUser admin (callActionWithParams AdminCreateCustomerAction [("name", "Dona Neide"), ("phone", "1434567890"), ("email", "")])
      customer <- query @User |> filterWhere (#accessRole, Customer) |> fetchOne

      customer.email `shouldBe` Nothing
      hasPassword customer `shouldBe` False
      query @PasswordLinkJob |> fetchCount >>= (`shouldBe` 0)

    scenario "gera o link de acesso quando o e-mail é incluído depois" do
      admin <- registerAdmin
      customer <- newRecord @User |> set #name "Neide" |> set #phone "1434567890" |> createRecord

      _ <- withUser admin (callActionWithParams (AdminUpdateCustomerAction customer.id) [("name", "Neide"), ("phone", "1434567890"), ("email", "neide@exemplo.com")])

      deliverQueuedMails

      isJust . (.passwordTokenHash) <$> fetch customer.id `shouldReturn` True

    scenario "não abre outros usuários pela área de clientes" do
      admin <- registerAdmin

      response <- withUser admin (callAction (AdminEditCustomerAction admin.id))

      response `responseStatusShouldBe` status404

    scenario "lista os clientes em ordem alfabética" do
      _ <- registerAdmin
      _ <- registerProfessional "Ana" []
      let names = "Átila" : map (\number -> "Cliente " <> Text.justifyRight 2 '0' (tshow number)) [1 .. 29 :: Int]
      forEach (reverse names) \name -> do
        _ <- newRecord @User |> set #name name |> set #phone "1434567890" |> createRecord
        pure ()

      firstPage <- fetchCustomerPage "" 1
      secondPage <- fetchCustomerPage "" 2
      beyondTheEnd <- fetchCustomerPage "" 9

      (firstPage.number, firstPage.count) `shouldBe` (1, 2)
      map (.name) firstPage.items `shouldBe` take 25 names
      map (.name) secondPage.items `shouldBe` drop 25 names
      beyondTheEnd.number `shouldBe` 1

    scenario "encontra o cliente pelo nome ou telefone" do
      _ <- registerCustomer "Patrícia"
      let namesFor search = map (.name) . (.items) <$> fetchCustomerPage search 1

      forEach ["PATRÍ", "patrí", "99123-4567"] \search -> namesFor search `shouldReturn` ["Patrícia"]
      forEach ["Zuleica", "%", "0000"] \search -> namesFor search `shouldReturn` []

  describe "profissionais" do
    scenario "cadastra o profissional com os serviços dele" do
      admin <- registerAdmin
      haircut <- registerService "Corte" 60 5000
      let params = [("name", "Ana"), ("phone", "14991234567"), ("email", "ana@exemplo.com"), ("serviceIds", idToParam haircut.id)]

      _ <- withUser admin (callActionWithParams AdminCreateProfessionalAction params)
      deliverQueuedMails
      professional <- query @Professional |> fetchOne
      user <- fetch professional.userId
      offers <- query @ProfessionalService |> fetch

      user.accessRole `shouldBe` Staff
      isJust user.passwordTokenHash `shouldBe` True
      map (.serviceId) offers `shouldBe` [haircut.id]

    scenario "permite ao administrador atender com o mesmo login" do
      admin <- registerAdmin

      _ <- withUser admin (callAction AdminCreateOwnProfessionalAction)
      _ <- withUser admin (callAction AdminCreateOwnProfessionalAction)
      schedule <- withUser admin (callAction ScheduleAction)

      query @Professional |> fetchCount >>= (`shouldBe` 1)
      schedule `responseStatusShouldBe` status200

  describe "horários e folgas" do
    scenario "salva os dias de funcionamento" do
      admin <- registerAdmin
      let save opening closing = withUser admin (callActionWithParams AdminUpdateBusinessHoursAction [("isOpen-2", "on"), ("opensAt-2", opening), ("closesAt-2", closing)])

      _ <- save "09:00" "18:00"
      refused <- save "18:00" "09:00"
      businessHours <- query @BusinessHour |> fetch

      refused `responseBodyShouldContain` "Confira os horários de terça-feira"
      map (\hours -> (hours.weekday, hours.opensAt, hours.closesAt)) businessHours `shouldBe` [(2, TimeOfDay 9 0 0, TimeOfDay 18 0 0)]

    scenario "recusa folga que termina antes de começar" do
      admin <- registerAdmin
      let save endsAt = withUser admin (callActionWithParams AdminCreateClosureAction [("startsAt", "2030-01-10T12:00"), ("endsAt", endsAt), ("reason", "Feriado")])

      refused <- save "2030-01-10T11:00"
      _ <- save "2030-01-10T13:00"

      refused `responseBodyShouldContain` "O fim precisa ser depois do início."
      query @Closure |> fetchCount >>= (`shouldBe` 1)

  describe "site" do
    scenario "começa com a identidade neutra" do
      settings <- fetchSalonSettings

      settings.salonName `shouldBe` "OpenSalon"
      isPresetInUse settings defaultPreset `shouldBe` True

    scenario "não duplica a configuração em acessos simultâneos" do
      settings <- mapConcurrently (const fetchSalonSettings) [1 .. 10 :: Int]

      length (nub (map (.id) settings)) `shouldBe` 1

    scenario "salva as informações do site" do
      admin <- registerAdmin

      _ <- withUser admin (callActionWithParams AdminUpdateSettingsAction settingsParams)
      settings <- fetchSalonSettings
      home <- callAction HomeAction

      settings.phone `shouldBe` "1434567890"
      settings.changeDeadlineInDays `shouldBe` 3
      home `responseBodyShouldContain` "Seu cabelo em boas maos"

    scenario "mostra o nome do salão no título das páginas" do
      _ <- fetchSalonSettings >>= updateRecord . set #salonName "Studio Leila"

      home <- callAction HomeAction
      services <- callAction ServicesAction

      home `responseBodyShouldContain` "<title>Studio Leila</title>"
      services `responseBodyShouldContain` "<title>Studio Leila | Serviços</title>"

    scenario "usa o favicon configurado até ele ser removido" do
      admin <- registerAdmin
      _ <- fetchSalonSettings >>= updateRecord . set #faviconUrl (Just "/salon_settings/favicon")

      before <- callAction HomeAction
      _ <- withUser admin (callActionWithParams AdminUpdateSettingsAction settingsParams)
      kept <- callAction HomeAction
      _ <- withUser admin (callActionWithParams AdminUpdateSettingsAction (("removeFavicon", "on") : settingsParams))
      after <- callAction HomeAction

      forEach [before, kept] (`responseBodyShouldContain` "<link rel=\"icon\" href=\"/salon_settings/favicon\"")
      after `responseBodyShouldNotContain` "rel=\"icon\""

    scenario "recusa textos maiores que as colunas" do
      admin <- registerAdmin

      forEach [("salonName", 81, "80"), ("headline", 121, "120"), ("description", 301, "300"), ("address", 201, "200")] \(field, size, limit) -> do
        response <- withUser admin (callActionWithParams AdminUpdateSettingsAction (override field (cs (concat (replicate size "a"))) settingsParams))
        response `responseBodyShouldContain` ("Use no máximo " <> limit <> " caracteres.")

    scenario "aplica as cores escolhidas nas variáveis do DaisyUI" do
      admin <- registerAdmin

      _ <- withUser admin (callActionWithParams AdminUpdateThemeAction [("primaryColor", "#1f6683"), ("accentColor", "#f4a582"), ("backgroundColor", "#f4f8fa")])
      home <- callAction HomeAction

      home `responseBodyShouldContain` "--color-primary: #1f6683;"

    scenario "recusa cores inválidas" do
      admin <- registerAdmin
      let save background = withUser admin (callActionWithParams AdminUpdateThemeAction [("primaryColor", "#1f6683"), ("accentColor", "#f4a582"), ("backgroundColor", background)])

      invalid <- save "red;}body{display:none"
      unreadable <- save "#808080"

      invalid `responseBodyShouldContain` "Informe uma cor no formato #a3285a."
      unreadable `responseBodyShouldContain` "Escolha um fundo mais claro ou mais escuro."
