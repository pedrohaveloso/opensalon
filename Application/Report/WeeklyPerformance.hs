module Application.Report.WeeklyPerformance where

import IHP.ControllerPrelude
import IHP.TypedSql (sqlQueryTyped, typedSql)

data WeekTotals = WeekTotals
  { revenueInCents :: Int,
    completedCount :: Int,
    cancelledCount :: Int,
    missedCount :: Int,
    openCount :: Int
  }
  deriving (Eq, Show)

data DayRevenue = DayRevenue
  { day :: Day,
    revenueInCents :: Int,
    completedCount :: Int
  }
  deriving (Eq, Show)

data RankedItem = RankedItem
  { name :: Text,
    revenueInCents :: Int,
    completedCount :: Int
  }
  deriving (Eq, Show)

data WeeklyPerformance = WeeklyPerformance
  { firstDay :: Day,
    totals :: WeekTotals,
    previousTotals :: WeekTotals,
    days :: [DayRevenue],
    services :: [RankedItem],
    professionals :: [RankedItem]
  }
  deriving (Eq, Show)

fetchWeeklyPerformance :: (?modelContext :: ModelContext, ?request :: Request) => Day -> IO WeeklyPerformance
fetchWeeklyPerformance firstDay = do
  forEach ["appointment_services", "services", "professionals", "users"] trackTableRead

  totals <- fetchWeekTotals firstDay
  previousTotals <- fetchWeekTotals (addDays (-7) firstDay)
  days <- fetchDayRevenues firstDay
  services <- fetchServiceRanking firstDay
  professionals <- fetchProfessionalRanking firstDay

  pure WeeklyPerformance {firstDay, totals, previousTotals, days, services, professionals}

weekBounds :: Day -> (LocalTime, LocalTime)
weekBounds firstDay = (LocalTime firstDay midnight, LocalTime (addDays 7 firstDay) midnight)

fetchWeekTotals :: (?modelContext :: ModelContext) => Day -> IO WeekTotals
fetchWeekTotals firstDay = do
  let (weekStart, weekEnd) = weekBounds firstDay

  rows <-
    sqlQueryTyped
      [typedSql|
        SELECT
          COALESCE(SUM(price_in_cents) FILTER (WHERE status = 'completed'), 0)::int AS revenue,
          COUNT(*) FILTER (WHERE status = 'completed') AS completed,
          COUNT(*) FILTER (WHERE status = 'cancelled') AS cancelled,
          COUNT(*) FILTER (WHERE status = 'no_show') AS missed,
          COUNT(*) FILTER (WHERE status IN ('pending', 'in_progress')) AS open
        FROM appointment_services
        WHERE starts_at >= ${weekStart} AND starts_at < ${weekEnd}
      |]

  let totalsFrom row =
        WeekTotals
          { revenueInCents = row.revenue,
            completedCount = fromIntegral row.completed,
            cancelledCount = fromIntegral row.cancelled,
            missedCount = fromIntegral row.missed,
            openCount = fromIntegral row.open
          }

  rows
    |> head
    |> maybe emptyTotals totalsFrom
    |> pure

emptyTotals :: WeekTotals
emptyTotals =
  WeekTotals {revenueInCents = 0, completedCount = 0, cancelledCount = 0, missedCount = 0, openCount = 0}

fetchDayRevenues :: (?modelContext :: ModelContext) => Day -> IO [DayRevenue]
fetchDayRevenues firstDay = do
  let (weekStart, weekEnd) = weekBounds firstDay

  rows <-
    sqlQueryTyped
      [typedSql|
        SELECT
          COALESCE(starts_at::date, CURRENT_DATE) AS day,
          COALESCE(SUM(price_in_cents), 0)::int AS revenue,
          COUNT(*) AS completed
        FROM appointment_services
        WHERE status = 'completed' AND starts_at >= ${weekStart} AND starts_at < ${weekEnd}
        GROUP BY starts_at::date
      |]

  let revenueOn day =
        rows
          |> find (\row -> row.day == day)
          |> maybe
            DayRevenue {day, revenueInCents = 0, completedCount = 0}
            (\row -> DayRevenue {day, revenueInCents = row.revenue, completedCount = fromIntegral row.completed})

  pure (map revenueOn [firstDay .. addDays 6 firstDay])

fetchServiceRanking :: (?modelContext :: ModelContext) => Day -> IO [RankedItem]
fetchServiceRanking firstDay = do
  let (weekStart, weekEnd) = weekBounds firstDay

  rows <-
    sqlQueryTyped
      [typedSql|
        SELECT
          services.name,
          COALESCE(SUM(appointment_services.price_in_cents), 0)::int AS revenue,
          COUNT(*) AS completed
        FROM appointment_services
        INNER JOIN services ON services.id = appointment_services.service_id
        WHERE appointment_services.status = 'completed'
          AND appointment_services.starts_at >= ${weekStart}
          AND appointment_services.starts_at < ${weekEnd}
        GROUP BY services.id, services.name
        ORDER BY revenue DESC, services.name
      |]

  pure (rows |> map (\row -> RankedItem {name = row.name, revenueInCents = row.revenue, completedCount = fromIntegral row.completed}))

fetchProfessionalRanking :: (?modelContext :: ModelContext) => Day -> IO [RankedItem]
fetchProfessionalRanking firstDay = do
  let (weekStart, weekEnd) = weekBounds firstDay

  rows <-
    sqlQueryTyped
      [typedSql|
        SELECT
          users.name,
          COALESCE(SUM(appointment_services.price_in_cents), 0)::int AS revenue,
          COUNT(*) AS completed
        FROM appointment_services
        INNER JOIN professionals ON professionals.id = appointment_services.professional_id
        INNER JOIN users ON users.id = professionals.user_id
        WHERE appointment_services.status = 'completed'
          AND appointment_services.starts_at >= ${weekStart}
          AND appointment_services.starts_at < ${weekEnd}
        GROUP BY professionals.id, users.name
        ORDER BY revenue DESC, users.name
      |]

  pure (rows |> map (\row -> RankedItem {name = row.name, revenueInCents = row.revenue, completedCount = fromIntegral row.completed}))
