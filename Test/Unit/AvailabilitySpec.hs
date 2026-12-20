module Test.Unit.AvailabilitySpec where

import Application.Booking.Availability
import Generated.Types
import IHP.ModelSupport
import IHP.Prelude
import Test.Hspec

wednesday :: Day
wednesday = fromGregorian 2026 12 23

at :: Int -> Int -> LocalTime
at hour minute = LocalTime wednesday (TimeOfDay hour minute 0)

between :: LocalTime -> LocalTime -> TimeSpan
between startsAt endsAt = TimeSpan {startsAt, endsAt}

haircut :: Id Service
haircut = "00000000-0000-0000-0000-000000000001"

coloring :: Id Service
coloring = "00000000-0000-0000-0000-000000000002"

ana :: Id Professional
ana = "10000000-0000-0000-0000-000000000001"

bia :: Id Professional
bia = "10000000-0000-0000-0000-000000000002"

agendaOf :: Id Professional -> ProfessionalAgenda
agendaOf professionalId =
  ProfessionalAgenda
    { professionalId,
      offeredServiceIds = [haircut, coloring],
      workingHours = Just (between (at 9 0) (at 12 0)),
      closedSpans = [],
      bookedSpans = []
    }

request :: Id Service -> Int -> RequestedService
request serviceId durationInMinutes =
  RequestedService {serviceId, durationInMinutes, preferredProfessionalId = Nothing}

requestWith :: Id Professional -> Id Service -> Int -> RequestedService
requestWith professionalId serviceId durationInMinutes =
  RequestedService {serviceId, durationInMinutes, preferredProfessionalId = Just professionalId}

tests :: Spec
tests = do
  describe "availableStarts" do
    it "oferece horários a cada 30 minutos até o fechamento" do
      availableStarts [agendaOf ana] [request haircut 60] (at 0 0)
        `shouldBe` [at 9 0, at 9 30, at 10 0, at 10 30, at 11 0]

    it "oferece o horário em que o serviço anterior termina" do
      let agenda = (agendaOf ana) {bookedSpans = [between (at 9 0) (at 9 40)]}

      availableStarts [agenda] [request haircut 60] (at 0 0)
        `shouldBe` [at 9 40, at 10 0, at 10 30, at 11 0]

    it "esconde os horários que já passaram" do
      availableStarts [agendaOf ana] [request haircut 60] (at 10 15)
        `shouldBe` [at 10 30, at 11 0]

    it "não oferece nada quando nenhum serviço foi pedido" do
      availableStarts [agendaOf ana] [] (at 0 0) `shouldBe` []

    it "não oferece nada quando o profissional não trabalha no dia" do
      let agenda = (agendaOf ana) {workingHours = Nothing}

      availableStarts [agenda] [request haircut 60] (at 0 0) `shouldBe` []

    it "não oferece nada quando os serviços não cabem no dia" do
      availableStarts [agendaOf ana] [request haircut 120, request coloring 90] (at 0 0) `shouldBe` []

    it "respeita as folgas" do
      let agenda = (agendaOf ana) {closedSpans = [between (at 9 0) (at 11 0)]}

      availableStarts [agenda] [request haircut 60] (at 0 0) `shouldBe` [at 11 0]

  describe "assignProfessionals" do
    it "coloca os serviços um depois do outro" do
      let assignments = assignProfessionals [agendaOf ana] [request haircut 40, request coloring 60] (at 9 0)

      map (.timeSpan) <$> assignments
        `shouldBe` Just [between (at 9 0) (at 9 40), between (at 9 40) (at 10 40)]

    it "mantém o mesmo profissional em serviços seguidos quando possível" do
      let agendas = [agendaOf ana, (agendaOf bia) {bookedSpans = [between (at 11 0) (at 12 0)]}]
      let assignments = assignProfessionals agendas [requestWith bia haircut 30, request coloring 30] (at 9 0)

      map (.professionalId) <$> assignments `shouldBe` Just [bia, bia]

    it "prefere o profissional com menos horários marcados" do
      let agendas = [(agendaOf ana) {bookedSpans = [between (at 11 0) (at 12 0)]}, agendaOf bia]

      map (.professionalId) <$> assignProfessionals agendas [request haircut 30] (at 9 0) `shouldBe` Just [bia]

    it "recusa o profissional escolhido quando ele está ocupado" do
      let agendas = [(agendaOf ana) {bookedSpans = [between (at 9 0) (at 10 0)]}, agendaOf bia]

      assignProfessionals agendas [requestWith ana haircut 30] (at 9 30) `shouldBe` Nothing

    it "recusa o profissional que não faz o serviço" do
      let agenda = (agendaOf ana) {offeredServiceIds = [coloring]}

      assignProfessionals [agenda] [request haircut 30] (at 9 0) `shouldBe` Nothing

  describe "overlaps" do
    it "aceita períodos encostados" do
      between (at 9 0) (at 10 0) `overlaps` between (at 10 0) (at 11 0) `shouldBe` False

    it "considera períodos parciais e contidos" do
      between (at 9 0) (at 10 0) `overlaps` between (at 9 59) (at 11 0) `shouldBe` True
      between (at 9 0) (at 12 0) `overlaps` between (at 10 0) (at 11 0) `shouldBe` True

  describe "sharedHours" do
    it "usa o horário em comum entre salão e profissional" do
      sharedHours wednesday (TimeOfDay 9 0 0, TimeOfDay 18 0 0) (TimeOfDay 8 0 0, TimeOfDay 14 0 0)
        `shouldBe` Just (between (at 9 0) (at 14 0))

    it "fica vazio sem horário em comum" do
      sharedHours wednesday (TimeOfDay 9 0 0, TimeOfDay 12 0 0) (TimeOfDay 12 0 0, TimeOfDay 18 0 0)
        `shouldBe` Nothing
