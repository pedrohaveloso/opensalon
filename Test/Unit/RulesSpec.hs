module Test.Unit.RulesSpec where

import Application.Booking.Rules
import Generated.Types
import IHP.ModelSupport
import IHP.Prelude
import Test.Hspec
import Test.QuickCheck (property, (==>))

december :: Int -> Day
december = fromGregorian 2026 12

serviceWith :: ServiceStatus -> Maybe Int -> Service
serviceWith status quantity = newRecord @Service |> set #status status |> set #quantity quantity

tests :: Spec
tests = do
  describe "isWithinChangeDeadline" do
    it "permite alterar até exatamente dois dias antes" do
      isWithinChangeDeadline 2 (december 23) (december 25) `shouldBe` True

    it "bloqueia a alteração quando faltam menos de dois dias" do
      isWithinChangeDeadline 2 (december 24) (december 25) `shouldBe` False

    it "bloqueia a alteração de agendamentos passados" do
      isWithinChangeDeadline 0 (december 26) (december 25) `shouldBe` False

    it "concorda com o último dia mostrado ao cliente" do
      property \deadline daysUntilAppointment ->
        deadline
          >= 0
          ==> let today = december 1
                  appointmentDay = addDays daysUntilAppointment today
               in isWithinChangeDeadline deadline today appointmentDay == (today <= lastDayToChange deadline appointmentDay)

  describe "suggestSameWeekDay" do
    it "sugere o dia do primeiro agendamento da semana" do
      suggestSameWeekDay (december 21) (december 25) [december 24, december 22] `shouldBe` Just (december 22)

    it "sugere um dia posterior quando o agendamento está nele" do
      suggestSameWeekDay (december 21) (december 22) [december 24] `shouldBe` Just (december 24)

    it "não sugere nada quando o dia pedido já é o primeiro" do
      suggestSameWeekDay (december 21) (december 22) [december 22, december 24] `shouldBe` Nothing

    it "ignora outras semanas" do
      suggestSameWeekDay (december 21) (december 28) [december 27] `shouldBe` Nothing

    it "trata o domingo como fim da semana" do
      suggestSameWeekDay (december 21) (december 27) [december 21] `shouldBe` Just (december 21)

    it "ignora dias passados" do
      suggestSameWeekDay (december 23) (december 25) [december 22] `shouldBe` Nothing

  describe "isBookable" do
    it "aceita serviços ativos com ou sem quantidade" do
      isBookable (serviceWith Active Nothing) `shouldBe` True
      isBookable (serviceWith Active (Just 1)) `shouldBe` True

    it "recusa serviços esgotados, indisponíveis e inativos" do
      isBookable (serviceWith Active (Just 0)) `shouldBe` False
      isBookable (serviceWith Unavailable Nothing) `shouldBe` False
      isBookable (serviceWith Inactive Nothing) `shouldBe` False

  describe "progressOf" do
    it "aguarda confirmação enquanto o agendamento está pendente" do
      progressOf AppointmentStatusPending [AppointmentServiceStatusPending] `shouldBe` AwaitingConfirmation

    it "fica concluído quando não há mais serviços em aberto" do
      progressOf Confirmed [Completed, NoShow, AppointmentServiceStatusCancelled] `shouldBe` Finished

    it "fica em atendimento quando só parte dos serviços foi feita" do
      progressOf Confirmed [Completed, AppointmentServiceStatusPending] `shouldBe` InService

    it "fica como falta quando o cliente não compareceu" do
      progressOf Confirmed [NoShow, AppointmentServiceStatusCancelled] `shouldBe` Missed

    it "fica agendado depois de confirmado" do
      progressOf Confirmed [AppointmentServiceStatusPending] `shouldBe` Scheduled

  describe "canBeRescheduled" do
    it "bloqueia agendamentos que já começaram" do
      canBeRescheduled Confirmed [AppointmentServiceStatusPending] `shouldBe` True
      canBeRescheduled Confirmed [Completed, AppointmentServiceStatusPending] `shouldBe` False
      canBeRescheduled AppointmentStatusCancelled [AppointmentServiceStatusCancelled] `shouldBe` False
