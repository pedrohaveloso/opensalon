module Application.Salon where

import Application.Theme (applyPreset, defaultPreset)
import Generated.Types
import IHP.ControllerPrelude
import IHP.TypedSql (sqlExecTyped, typedSql)

fetchSalonSettings :: (?modelContext :: ModelContext) => IO SalonSetting
fetchSalonSettings =
  query @SalonSetting
    |> fetchOneOrNothing
    >>= maybe createDefaultSettings pure

createDefaultSettings :: (?modelContext :: ModelContext) => IO SalonSetting
createDefaultSettings = do
  let SalonSetting {salonName, headline, description, primaryColor, accentColor, backgroundColor} = defaultSalonSettings

  _ <-
    sqlExecTyped
      [typedSql|
        INSERT INTO salon_settings (salon_name, headline, description, primary_color, accent_color, background_color)
        VALUES (${salonName}, ${headline}, ${description}, ${primaryColor}, ${accentColor}, ${backgroundColor})
        ON CONFLICT (is_current) DO NOTHING
      |]

  query @SalonSetting |> fetchOne

defaultSalonSettings :: SalonSetting
defaultSalonSettings =
  newRecord @SalonSetting
    |> set #salonName "OpenSalon"
    |> set #headline "Marque um horário no salão"
    |> set #description "Escolha os serviços, o profissional e o melhor horário para você!"
    |> applyPreset defaultPreset
