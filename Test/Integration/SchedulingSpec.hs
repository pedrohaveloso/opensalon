module Test.Integration.SchedulingSpec where

import Application.Booking.Conflicts
import Application.Booking.Scheduling
import Application.Salon (fetchSalonSettings)
import Control.Concurrent (threadDelay)
import Data.Either (isRight)
import Test.Integration.Support

tests :: SpecWith Scenario
tests = do
  describe "bookAppointment" do
    scenario "marca vários serviços em sequência" do
      openSalonEveryDay
      haircut <- registerService "Corte" 40 5000
      coloring <- registerService "Coloração" 90 18000
      _ <- registerProfessional "Ana" [haircut, coloring]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks

      appointment <- book AppointmentStatusPending customer [haircut, coloring] (atHour monday 9)
      _ <- haircut |> set #priceInCents 9900 |> updateRecord
      services <- servicesOf appointment

      appointment.status `shouldBe` AppointmentStatusPending
      map (.startsAt) services `shouldBe` [atHour monday 9, LocalTime monday (TimeOfDay 9 40 0)]
      map (.priceInCents) services `shouldBe` [5000, 18000]

    scenario "recusa um horário já ocupado" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      _ <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      _ <- book AppointmentStatusPending customer [haircut] (atHour monday 9)

      bookAppointment AppointmentStatusPending (requestFor customer [haircut] (atHour monday 9))
        `shouldReturn` Left TimeNotAvailable

    scenario "não agenda o mesmo horário duas vezes ao mesmo tempo" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      _ <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      _ <- fetchSalonSettings
      openConnections 10

      forEach [9 .. 17] \hour -> do
        let request = requestFor customer [haircut] (atHour monday hour)
        results <- mapConcurrently (\_ -> bookAppointment AppointmentStatusPending request) [1 .. 10 :: Int]
        length (filter isRight results) `shouldBe` 1

    scenario "recusa dias em que o salão não abre" do
      haircut <- registerService "Corte" 60 5000
      _ <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks

      bookAppointment AppointmentStatusPending (requestFor customer [haircut] (atHour monday 9))
        `shouldReturn` Left TimeNotAvailable

    scenario "recusa horários que já passaram" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      _ <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks

      bookAppointment AppointmentStatusPending (requestFor customer [haircut] (atHour (addDays (-28) monday) 9))
        `shouldReturn` Left TimeNotAvailable

    scenario "recusa serviços indisponíveis, inativos e pedidos vazios" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      _ <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      let request = requestFor customer [haircut] (atHour monday 9)

      _ <- haircut |> set #status Unavailable |> updateRecord
      bookAppointment AppointmentStatusPending request `shouldReturn` Left (ServiceNotBookable "Corte")

      _ <- haircut |> set #status Inactive |> updateRecord
      bookAppointment AppointmentStatusPending request `shouldReturn` Left (ServiceNotBookable "Corte")

      bookAppointment AppointmentStatusPending (requestFor customer [] (atHour monday 9)) `shouldReturn` Left NoServiceChosen

  describe "quantidade do serviço" do
    scenario "acompanha os agendamentos e cancelamentos" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000 >>= updateRecord . set #quantity (Just 1)
      _ <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks

      appointment <- book AppointmentStatusPending customer [haircut] (atHour monday 9)
      quantityOf haircut `shouldReturn` Just 0

      bookAppointment AppointmentStatusPending (requestFor customer [haircut] (atHour monday 14))
        `shouldReturn` Left (ServiceNotBookable "Corte")

      _ <- cancelAppointment appointment
      quantityOf haircut `shouldReturn` Just 1

      _ <- cancelAppointment appointment
      quantityOf haircut `shouldReturn` Just 1

    scenario "não devolve a quantidade que não descontou" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      _ <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      appointment <- book AppointmentStatusPending customer [haircut] (atHour monday 9)

      _ <- haircut |> set #quantity (Just 5) |> updateRecord
      _ <- cancelAppointment appointment

      quantityOf haircut `shouldReturn` Just 5

    scenario "permite remarcar o último serviço disponível" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000 >>= updateRecord . set #quantity (Just 1)
      _ <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      appointment <- book Confirmed customer [haircut] (atHour monday 9)

      Right rescheduled <- rescheduleAppointment RequireConfirmation appointment (requestFor customer [haircut] (atHour monday 10))

      rescheduled.startsAt `shouldBe` atHour monday 10
      quantityOf haircut `shouldReturn` Just 0

  describe "rescheduleAppointment" do
    scenario "não conta o próprio agendamento como ocupado" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      _ <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      appointment <- book Confirmed customer [haircut] (atHour monday 9)

      Right rescheduled <-
        rescheduleAppointment KeepStatus appointment (requestFor customer [haircut] (LocalTime monday (TimeOfDay 9 30 0)))

      rescheduled.startsAt `shouldBe` LocalTime monday (TimeOfDay 9 30 0)

    scenario "recusa agendamentos com serviço concluído" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      _ <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      appointment <- book Confirmed customer [haircut] (atHour monday 9)
      [service] <- servicesOf appointment
      _ <- changeServiceStatus service Completed

      rescheduleAppointment KeepStatus appointment (requestFor customer [haircut] (atHour monday 11))
        `shouldReturn` Left AppointmentAlreadyStarted

    scenario "guarda os serviços que já tinham sido cancelados" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      beard <- registerService "Barba" 30 3000
      _ <- registerProfessional "Ana" [haircut, beard]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      appointment <- book Confirmed customer [haircut, beard] (atHour monday 9)
      [_, cancelled] <- servicesOf appointment
      _ <- changeServiceStatus cancelled AppointmentServiceStatusCancelled
      _ <- beard |> set #priceInCents 4000 |> updateRecord

      Right rescheduled <- rescheduleAppointment KeepStatus appointment (requestFor customer [haircut, beard] (atHour monday 14))
      services <- servicesOf rescheduled

      map (\service -> (service.serviceId, service.status, service.priceInCents)) services
        `shouldBe` [ (beard.id, AppointmentServiceStatusCancelled, 3000),
                     (haircut.id, AppointmentServiceStatusPending, 5000),
                     (beard.id, AppointmentServiceStatusPending, 4000)
                   ]

  describe "confirmAppointment" do
    scenario "não reativa um agendamento cancelado enquanto a página estava aberta" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      _ <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      pendingAppointment <- book AppointmentStatusPending customer [haircut] (atHour monday 9)
      _ <- cancelAppointment pendingAppointment

      confirmAppointment pendingAppointment `shouldReturn` Left AppointmentNotPending
      (.status) <$> fetch pendingAppointment.id `shouldReturn` AppointmentStatusCancelled

  describe "changeServiceStatus" do
    scenario "cancela o agendamento quando todos os serviços são cancelados" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      beard <- registerService "Barba" 30 3000
      _ <- registerProfessional "Ana" [haircut, beard]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      appointment <- book Confirmed customer [haircut, beard] (atHour monday 9)
      [firstService, secondService] <- servicesOf appointment

      _ <- changeServiceStatus firstService AppointmentServiceStatusCancelled
      (.status) <$> fetch appointment.id `shouldReturn` Confirmed

      _ <- changeServiceStatus secondService AppointmentServiceStatusCancelled
      (.status) <$> fetch appointment.id `shouldReturn` AppointmentStatusCancelled

    scenario "não reabre um serviço cancelado" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      _ <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      appointment <- book Confirmed customer [haircut] (atHour monday 9)
      [service] <- servicesOf appointment
      _ <- cancelAppointment appointment

      _ <- changeServiceStatus service Completed

      (.status) <$> fetch service.id `shouldReturn` AppointmentServiceStatusCancelled

  describe "fetchConflictingAppointmentIds" do
    scenario "lista os agendamentos atingidos por uma folga" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      _ <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      affected <- book Confirmed customer [haircut] (atHour monday 9)
      _ <- book Confirmed customer [haircut] (atHour monday 15)
      fetchConflictingAppointmentIds `shouldReturn` []

      _ <- newRecord @Closure |> set #startsAt (atHour monday 8) |> set #endsAt (atHour monday 12) |> createRecord

      fetchConflictingAppointmentIds `shouldReturn` [affected.id]
      (.status) <$> fetch affected.id `shouldReturn` Confirmed

    scenario "usa o horário de cada dia da semana" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      _ <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      onMonday <- book Confirmed customer [haircut] (atHour monday 9)
      onTuesday <- book Confirmed customer [haircut] (atHour (addDays 1 monday) 9)
      _ <- book Confirmed customer [haircut] (atHour (addDays 2 monday) 9)

      _ <- newRecord @Closure |> set #startsAt (atHour monday 8) |> set #endsAt (atHour monday 12) |> createRecord
      tuesdayHours <- query @BusinessHour |> filterWhere (#weekday, 2) |> fetchOne
      _ <- tuesdayHours |> set #opensAt (TimeOfDay 13 0 0) |> updateRecord

      fetchConflictingAppointmentIds `shouldReturn` [onMonday.id, onTuesday.id]

    scenario "inclui os agendamentos de um profissional desativado" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      professional <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      appointment <- book Confirmed customer [haircut] (atHour monday 9)

      _ <- professional |> set #isActive False |> updateRecord

      fetchConflictingAppointmentIds `shouldReturn` [appointment.id]

openConnections :: (?modelContext :: ModelContext) => Int -> IO ()
openConnections count = do
  _ <- mapConcurrently (\_ -> withTransaction (query @Service |> fetchCount >> threadDelay 100000)) [1 .. count]
  pure ()

quantityOf :: (?modelContext :: ModelContext) => Service -> IO (Maybe Int)
quantityOf service = (.quantity) <$> fetch service.id
