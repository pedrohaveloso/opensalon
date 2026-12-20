module Application.Clock where

import qualified IHP.EnvVar as EnvVar
import IHP.ModelSupport
import IHP.Prelude
import IHP.TypedSql (sqlQueryTyped, typedSql)

currentSalonTime :: (?modelContext :: ModelContext) => IO LocalTime
currentSalonTime = do
  timezone :: Text <- EnvVar.envOrDefault "SALON_TIMEZONE" "America/Sao_Paulo"

  sqlQueryTyped [typedSql| SELECT COALESCE(now() AT TIME ZONE ${timezone}::text, LOCALTIMESTAMP) |]
    >>= maybe (error "bd não informou o horário") pure
    . head

currentSalonDay :: (?modelContext :: ModelContext) => IO Day
currentSalonDay = (.localDay) <$> currentSalonTime
