module Test.Integration.ReportSpec where

import Application.Report.WeeklyPerformance
import Test.Integration.Support

tests :: SpecWith Scenario
tests = do
  describe "desempenho da semana" do
    scenario "soma os serviços concluídos na semana" do
      haircut <- registerService "Corte" 60 5000
      coloring <- registerService "Coloração" 60 20000
      ana <- registerProfessional "Ana" [haircut, coloring]
      customer <- registerCustomer "Bruna"
      monday <- mondayInTwoWeeks
      let sunday = addDays 6 monday
      _ <- createAppointmentOn customer haircut ana Completed (atHour monday 9)
      _ <- createAppointmentOn customer coloring ana Completed (atHour sunday 17)
      _ <- createAppointmentOn customer coloring ana NoShow (atHour monday 10)
      _ <- createAppointmentOn customer coloring ana AppointmentServiceStatusCancelled (atHour monday 11)
      _ <- createAppointmentOn customer haircut ana AppointmentServiceStatusPending (atHour monday 12)
      _ <- createAppointmentOn customer haircut ana Completed (atHour (addDays (-1) monday) 9)
      _ <- createAppointmentOn customer haircut ana Completed (atHour (addDays 7 monday) 9)

      performance <- fetchWeeklyPerformance monday

      performance.totals `shouldBe` WeekTotals {revenueInCents = 25000, completedCount = 2, cancelledCount = 1, missedCount = 1, openCount = 1}
      performance.previousTotals.revenueInCents `shouldBe` 5000
      map (.revenueInCents) performance.days `shouldBe` [5000, 0, 0, 0, 0, 0, 20000]
      map (.name) performance.services `shouldBe` ["Coloração", "Corte"]
      performance.professionals `shouldBe` [RankedItem {name = "Ana", revenueInCents = 25000, completedCount = 2}]

    scenario "funciona em uma semana vazia" do
      monday <- mondayInTwoWeeks

      performance <- fetchWeeklyPerformance monday

      performance.totals `shouldBe` emptyTotals
