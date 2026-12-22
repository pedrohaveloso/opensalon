module Test.Integration.MailSpec where

import Application.Booking.Details
import Application.Booking.Scheduling
import Application.Salon (fetchSalonSettings)
import qualified Data.TMap as TMap
import qualified Data.Text as Text
import IHP.HSX.Markup (renderMarkupText)
import IHP.Mail
import Test.Integration.Mailbox (subjectsSentTo)
import Test.Integration.Support
import Web.Form.ServiceStatus
import Web.Mail.AppointmentMail
import Web.Mail.Delivery
import Web.Mail.PasswordLinkMail
import WorkerMain ()

tests :: SpecWith Scenario
tests = do
  describe "e-mails" do
    scenario "descreve o agendamento em todos os avisos" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      _ <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      appointment <- book Confirmed customer [haircut] (atHour monday 9)
      details <- fetchDetailsOf appointment
      settings <- fetchSalonSettings

      forEach allNotices \notice -> do
        let content = htmlOf AppointmentMail {notice, details, settings}

        forEach ["Bruna", "Corte", "Ana", "09:00", "R$ 50,00", noticeTitle notice, "/appointment/" <> tshow appointment.id] \expected ->
          content `shouldSatisfy` (expected `Text.isInfixOf`)

    scenario "leva o link de senha para o endereço certo" do
      user <- registerCustomer "Bruna"
      settings <- fetchSalonSettings

      let content = htmlOf PasswordLinkMail {purpose = FirstAccess, user, token = "abc-123", settings}

      content `shouldSatisfy` ("http://localhost:8000/reset-password/reset/abc-123" `Text.isInfixOf`)

    scenario "avisa o cliente quando ele mesmo cancela" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      _ <- registerProfessional "Ana" [haircut]
      customer <- registerCustomer "Celina"
      monday <- mondayInTwoWeeks
      appointment <- book Confirmed customer [haircut] (atHour monday 9)

      _ <- withUser customer (callAction (CancelAppointmentAction appointment.id))

      deliverQueuedMails
      subjects <- subjectsSentTo "celina@exemplo.com"
      length subjects `shouldBe` 1
      forEach subjects (`shouldSatisfy` ("cancelado" `Text.isInfixOf`))

    scenario "avisa o cliente quando o salão cancela um serviço" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      beard <- registerService "Barba" 30 3000
      _ <- registerProfessional "Ana" [haircut, beard]
      admin <- registerAdmin
      customer <- registerCustomer "Damiana"
      monday <- mondayInTwoWeeks
      appointment <- book Confirmed customer [haircut, beard] (atHour monday 9)
      [firstService, secondService] <- servicesOf appointment
      let cancel service = withUser admin (callActionWithParams (AdminUpdateAppointmentServiceAction service.id) [("status", "cancelled")])

      _ <- cancel firstService
      deliverQueuedMails
      afterFirst <- subjectsSentTo "damiana@exemplo.com"
      _ <- cancel secondService
      _ <- cancel secondService
      deliverQueuedMails
      afterSecond <- subjectsSentTo "damiana@exemplo.com"

      map ("alterado" `Text.isInfixOf`) afterFirst `shouldBe` [True]
      map ("cancelado" `Text.isInfixOf`) afterSecond `shouldBe` [False, True]

    scenario "não avisa quando o serviço só muda de andamento" do
      noticeOfChange ServiceUpdated `shouldBe` Nothing

    scenario "mostra só os serviços que continuam marcados" do
      openSalonEveryDay
      haircut <- registerService "Corte" 60 5000
      beard <- registerService "Barba" 30 3000
      _ <- registerProfessional "Ana" [haircut, beard]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      appointment <- book Confirmed customer [haircut, beard] (atHour monday 9)
      [_, secondService] <- servicesOf appointment
      _ <- changeServiceStatus secondService AppointmentServiceStatusCancelled
      details <- fetchDetailsOf appointment
      settings <- fetchSalonSettings

      let content = htmlOf AppointmentMail {notice = AppointmentChanged, details, settings}

      content `shouldSatisfy` ("Corte" `Text.isInfixOf`)
      content `shouldNotSatisfy` ("Barba" `Text.isInfixOf`)

  describe "fila de e-mails" do
    scenario "tenta de novo quando o servidor de e-mail volta" do
      customer <- registerCustomer "Eulália" >>= updateRecord . set #email (Just "eulalia@exemplo.com")
      sendPasswordLink FirstAccess customer

      deliverQueuedMailsWith (withoutMailServer ?request.frameworkConfig) `shouldThrow` anyException
      whileDown <- subjectsSentTo "eulalia@exemplo.com"
      deliverQueuedMails
      afterwards <- subjectsSentTo "eulalia@exemplo.com"

      whileDown `shouldBe` []
      length afterwards `shouldBe` 1

    scenario "não avisa da confirmação depois do cancelamento" do
      appointment <- bookFor "Fabiana"
      notifyCustomer AppointmentConfirmed appointment
      Right cancelledAppointment <- cancelAppointment appointment
      notifyCustomer AppointmentCancelled cancelledAppointment

      deliverQueuedMails
      subjects <- subjectsSentTo "fabiana@exemplo.com"

      map ("cancelado" `Text.isInfixOf`) subjects `shouldBe` [True]

    scenario "ignora clientes sem e-mail" do
      appointment <- bookFor "Gilda"
      customer <- fetch appointment.customerId >>= updateRecord . set #email Nothing
      notifyCustomer AppointmentConfirmed appointment
      sendPasswordLink FirstAccess customer

      deliverQueuedMails

      subjectsSentTo "gilda@exemplo.com" `shouldReturn` []

    scenario "tem um executor para cada tipo de e-mail" do
      length (workers RootApplication) `shouldBe` 3

bookFor :: (?modelContext :: ModelContext) => Text -> IO Appointment
bookFor name = do
  openSalonEveryDay
  haircut <- registerService "Corte" 60 5000
  _ <- registerProfessional "Ana" [haircut]
  customer <- registerCustomer name
  monday <- mondayInTwoWeeks
  book Confirmed customer [haircut] (atHour monday 9)

withoutMailServer :: FrameworkConfig -> FrameworkConfig
withoutMailServer frameworkConfig =
  frameworkConfig {appConfig = TMap.insert unreachableServer frameworkConfig.appConfig}
  where
    unreachableServer = SMTP {host = "127.0.0.1", port = 1, credentials = Nothing, encryption = Unencrypted}

allNotices :: [AppointmentNotice]
allNotices = [minBound .. maxBound]

htmlOf :: (BuildMail mail, ?request :: Request) => mail -> Text
htmlOf mail =
  let ?context = ?request
   in renderMarkupText (html mail)
