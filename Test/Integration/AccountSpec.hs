module Test.Integration.AccountSpec where

import Application.Account
import Application.EmailConfirmation
import Application.Session
import Network.Wai (Response)
import Test.Integration.Mailbox (subjectsSentTo)
import Test.Integration.Support

registration :: [(ByteString, ByteString)]
registration =
  [ ("name", "Bruna Lima"),
    ("email", " Bruna@Exemplo.com "),
    ("phone", "(14) 99123-4567"),
    ("password", "senha-segura")
  ]

replacing :: ByteString -> ByteString -> [(ByteString, ByteString)] -> [(ByteString, ByteString)]
replacing name value = map (\(field, current) -> if field == name then (field, value) else (field, current))

registerUnconfirmed :: (?modelContext :: ModelContext) => IO User
registerUnconfirmed = registerCustomer "Bruna" >>= updateRecord . set #emailConfirmedAt Nothing

enter :: (ContextParameters WebApplication) => ByteString -> IO Response
enter password = callActionWithParams CreateSessionAction [("email", "bruna@exemplo.com"), ("password", password)]

isSignedIn :: (ContextParameters WebApplication) => Response -> IO Bool
isSignedIn device = (== "/appointment") . locationOf <$> withCookiesFrom device (callAction NewSessionAction)

tests :: SpecWith Scenario
tests = do
  describe "cadastro" do
    scenario "cria um cliente" do
      _ <- callActionWithParams CreateRegistrationAction registration
      user <- query @User |> fetchOne

      user.email `shouldBe` Just "bruna@exemplo.com"
      user.phone `shouldBe` "14991234567"
      user.accessRole `shouldBe` Customer
      verifyPassword user "senha-segura" `shouldBe` True

    scenario "nunca cria um administrador" do
      _ <- callActionWithParams CreateRegistrationAction (("accessRole", "admin") : registration)

      (.accessRole) <$> (query @User |> fetchOne) `shouldReturn` Customer

    scenario "recusa dados inválidos" do
      let refusals =
            [ ("name", "  ", "Preencha esse campo."),
              ("name", cs (concat (replicate 121 "a")), "Use no máximo 120 caracteres."),
              ("email", "", "Preencha esse campo."),
              ("email", "bruna", "Informe um e-mail válido"),
              ("email", cs (concat (replicate 250 "a") <> "@exemplo.com"), "Use no máximo 254 caracteres."),
              ("phone", "123", "Informe o telefone com DDD"),
              ("password", "curta", "pelo menos 8 caracteres"),
              ("password", cs (concat (replicate 129 "a")), "Use no máximo 128 caracteres.")
            ]

      forEach refusals \(field, value, message) -> do
        response <- callActionWithParams CreateRegistrationAction (replacing field value registration)
        response `responseBodyShouldContain` message

      query @User |> fetchCount >>= (`shouldBe` 0)

    scenario "recusa e-mail repetido" do
      _ <- registerCustomer "Bruna"

      response <- callActionWithParams CreateRegistrationAction registration

      response `responseBodyShouldContain` "Esse e-mail já está cadastrado."
      query @User |> fetchCount >>= (`shouldBe` 1)

  describe "entrada" do
    scenario "leva cada pessoa para a sua área" do
      _ <- registerCustomer "Bruna"
      _ <- registerAdmin
      _ <- registerProfessional "Ana" []

      forEach [("bruna", "/appointment"), ("leila", "/admin"), ("ana", "/schedule")] \(name, path) -> do
        response <- callActionWithParams CreateSessionAction [("email", name <> "@exemplo.com"), ("password", "senha-segura")]
        response `shouldRedirectTo` path

    scenario "volta para a página de agendar depois da entrada do cliente" do
      _ <- registerAdmin
      _ <- registerProfessional "Ana" []
      _ <- registerCustomer "Bruna"

      forEach [("leila", "/admin"), ("ana", "/schedule"), ("bruna", "/appointment/new")] \(name, path) -> do
        visit <- visiting "/appointment/new" (callAction NewAppointmentAction)
        response <- withCookiesFrom visit (callActionWithParams CreateSessionAction [("email", name <> "@exemplo.com"), ("password", "senha-segura")])
        response `shouldRedirectTo` path

    scenario "usa a mesma mensagem para senha errada e e-mail desconhecido" do
      _ <- registerCustomer "Bruna"

      forEach ["bruna@exemplo.com", "ninguem@exemplo.com"] \email -> do
        response <- callActionWithParams CreateSessionAction [("email", email), ("password", "errada")]
        response `responseBodyShouldContain` "E-mail ou senha incorretos."

    scenario "bloqueia depois de 10 tentativas erradas" do
      _ <- registerCustomer "Bruna"
      let signIn password = callActionWithParams CreateSessionAction [("email", "bruna@exemplo.com"), ("password", password)]

      forM_ [1 .. 10 :: Int] \_ -> signIn "errada"
      response <- signIn "senha-segura"

      response `responseBodyShouldContain` "Muitas tentativas erradas."

    scenario "recusa quem ainda não criou a senha" do
      _ <- registerCustomer "Bruna" >>= updateRecord . set #passwordHash Nothing

      response <- callActionWithParams CreateSessionAction [("email", "bruna@exemplo.com"), ("password", "")]

      response `responseBodyShouldContain` "E-mail ou senha incorretos."

  describe "link de senha" do
    scenario "não aceita o mesmo link duas vezes" do
      user <- registerCustomer "Bruna"
      token <- issuePasswordToken ForgottenPassword user

      _ <- callActionWithParams (UpdatePasswordResetAction token) [("password", "outra-senha")]
      changedUser <- fetch user.id
      secondAttempt <- callActionWithParams (UpdatePasswordResetAction token) [("password", "terceira-senha")]

      verifyPassword changedUser "outra-senha" `shouldBe` True
      secondAttempt `shouldRedirectTo` "/reset-password"

    scenario "expira" do
      now <- getCurrentTime
      user <- registerCustomer "Bruna"
      token <- issuePasswordToken ForgottenPassword user
      _ <- fetch user.id >>= updateRecord . set #passwordTokenExpiresAt (Just (addUTCTime (-1) now))

      response <- callAction (EditPasswordResetAction token)

      response `shouldRedirectTo` "/reset-password"

    scenario "guarda só o resumo do link" do
      user <- registerCustomer "Bruna"
      token <- issuePasswordToken ForgottenPassword user
      Just storedHash <- (.passwordTokenHash) <$> fetch user.id

      validLink <- callAction (EditPasswordResetAction token)
      storedValue <- callAction (EditPasswordResetAction storedHash)

      storedHash `shouldNotBe` token
      validLink `responseStatusShouldBe` status200
      storedValue `shouldRedirectTo` "/reset-password"

    scenario "não revela se o e-mail existe" do
      _ <- registerCustomer "Bruna"

      known <- callActionWithParams CreatePasswordResetAction [("email", "bruna@exemplo.com")]
      unknown <- callActionWithParams CreatePasswordResetAction [("email", "ninguem@exemplo.com")]

      locationOf known `shouldBe` locationOf unknown

  describe "confirmação de e-mail" do
    scenario "só deixa agendar depois de confirmar o e-mail" do
      _ <- callActionWithParams CreateRegistrationAction registration
      deliverQueuedMails
      user <- query @User |> fetchOne
      subjects <- subjectsSentTo "bruna@exemplo.com"

      blocked <- withUser user (callAction NewAppointmentAction)
      _ <- withUser user (callAction CreateAppointmentAction)

      subjects `shouldContain` ["Confirme seu e-mail"]
      blocked `shouldRedirectTo` "/appointment"
      query @Appointment |> fetchCount >>= (`shouldBe` 0)

      token <- issueConfirmationToken user
      _ <- callAction (ConfirmEmailAction token)
      secondClick <- callAction (ConfirmEmailAction token)
      confirmedUser <- fetch user.id
      allowed <- withUser confirmedUser (callAction NewAppointmentAction)

      hasConfirmedEmail confirmedUser `shouldBe` True
      secondClick `shouldRedirectTo` "/login"
      allowed `responseStatusShouldBe` status200

    scenario "recusa link vencido ou desconhecido" do
      now <- getCurrentTime
      user <- registerUnconfirmed
      token <- issueConfirmationToken user
      _ <- fetch user.id >>= updateRecord . set #emailTokenExpiresAt (Just (addUTCTime (-1) now))

      forEach [token, "desconhecido"] \link -> do
        response <- callAction (ConfirmEmailAction link)
        response `shouldRedirectTo` "/login"

      hasConfirmedEmail <$> fetch user.id `shouldReturn` False

    scenario "pede nova confirmação quando o e-mail muda" do
      user <- registerCustomer "Bruna"
      confirmationToken <- issueConfirmationToken user
      passwordToken <- issuePasswordToken ForgottenPassword user
      let newData = replacing "password" "" (replacing "email" "nova@exemplo.com" registration)

      _ <- withUser user (callActionWithParams UpdateProfileAction newData)
      _ <- callAction (ConfirmEmailAction confirmationToken)
      oldPasswordLink <- callAction (EditPasswordResetAction passwordToken)
      deliverQueuedMails

      hasConfirmedEmail <$> fetch user.id `shouldReturn` False
      oldPasswordLink `shouldRedirectTo` "/reset-password"
      subjectsSentTo "nova@exemplo.com" `shouldReturn` ["Confirme seu e-mail"]

    scenario "mantém a confirmação quando o e-mail continua o mesmo" do
      user <- registerCustomer "Bruna"

      _ <- withUser user (callActionWithParams UpdateProfileAction (replacing "password" "" registration))

      hasConfirmedEmail <$> fetch user.id `shouldReturn` True

    scenario "confirma o e-mail de quem cria a senha pelo link" do
      user <- registerUnconfirmed
      token <- issuePasswordToken FirstAccess user

      _ <- callActionWithParams (UpdatePasswordResetAction token) [("password", "outra-senha")]

      hasConfirmedEmail <$> fetch user.id `shouldReturn` True

    scenario "reenvia o link no máximo uma vez por minuto" do
      user <- registerUnconfirmed

      _ <- withUser user (callAction ResendEmailConfirmationAction)
      _ <- withUser user (callAction ResendEmailConfirmationAction)

      query @EmailConfirmationJob |> fetchCount >>= (`shouldBe` 1)

  describe "sessões" do
    scenario "mantém vários dispositivos ao mesmo tempo" do
      _ <- registerCustomer "Bruna"
      computer <- enter "senha-segura"
      phone <- enter "senha-segura"

      _ <- withCookiesFrom computer (callAction DeleteSessionAction)

      isSignedIn phone `shouldReturn` True

    scenario "encerra os outros dispositivos quando a senha muda" do
      _ <- registerCustomer "Bruna"
      computer <- enter "senha-segura"
      phone <- enter "senha-segura"

      changed <- withCookiesFrom computer (callActionWithParams UpdateProfileAction (replacing "password" "outra-senha" registration))

      isSignedIn changed `shouldReturn` True
      isSignedIn computer `shouldReturn` False
      isSignedIn phone `shouldReturn` False

    scenario "mantém os outros dispositivos quando só os dados mudam" do
      _ <- registerCustomer "Bruna"
      computer <- enter "senha-segura"
      phone <- enter "senha-segura"

      _ <- withCookiesFrom computer (callActionWithParams UpdateProfileAction (replacing "password" "" registration))

      isSignedIn phone `shouldReturn` True

    scenario "encerra os dispositivos quando a senha é trocada pelo link" do
      user <- registerCustomer "Bruna"
      phone <- enter "senha-segura"
      token <- issuePasswordToken ForgottenPassword user

      changed <- callActionWithParams (UpdatePasswordResetAction token) [("password", "outra-senha")]

      isSignedIn changed `shouldReturn` True
      isSignedIn phone `shouldReturn` False

    scenario "sai de todos os dispositivos (inclusive do atual)" do
      _ <- registerCustomer "Bruna"
      computer <- enter "senha-segura"
      phone <- enter "senha-segura"

      response <- withCookiesFrom computer (callAction EndAllSessionsAction)

      response `shouldRedirectTo` "/login"
      forEach [response, computer, phone] \device -> isSignedIn device `shouldReturn` False
      enter "senha-segura" >>= isSignedIn >>= (`shouldBe` True)

    scenario "interrompe a atualização ao vivo de uma sessão encerrada" do
      user <- registerCustomer "Bruna"
      requireOpenSession user

      endAllSessions user

      requireOpenSession user `shouldThrow` (\SessionEnded -> True)

  describe "meus dados" do
    scenario "mostra o telefone formatado no campo" do
      user <- registerCustomer "Bruna"

      response <- withUser user (callAction EditProfileAction)

      response `responseBodyShouldContain` "value=\"(14) 99123-4567\""

    scenario "mantém a senha quando o campo fica em branco" do
      user <- registerCustomer "Bruna"

      _ <- withUser user (callActionWithParams UpdateProfileAction (replacing "password" "" (replacing "name" "Bruna Souza" registration)))
      changedUser <- fetch user.id

      changedUser.name `shouldBe` "Bruna Souza"
      verifyPassword changedUser "senha-segura" `shouldBe` True
