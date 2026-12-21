module Application.Demo.Data where

import Generated.Types
import IHP.Prelude

data DemoService = DemoService
  { name :: Text,
    description :: Text,
    priceInCents :: Int,
    durationInMinutes :: Int,
    status :: ServiceStatus,
    quantity :: Maybe Int,
    photo :: Maybe Text
  }

data DemoPerson = DemoPerson
  { name :: Text,
    email :: Maybe Text,
    phone :: Text
  }

data DemoProfessional = DemoProfessional
  { person :: DemoPerson,
    accessRole :: UserRole,
    serviceNames :: [Text]
  }

data DemoAppointment = DemoAppointment
  { customerName :: Text,
    professionalName :: Text,
    serviceNames :: [Text],
    workingDaysFromToday :: Int,
    startsAt :: TimeOfDay,
    status :: AppointmentStatus,
    serviceStatus :: AppointmentServiceStatus,
    notes :: Text
  }

data DemoSlide = DemoSlide
  { photo :: Text,
    description :: Text
  }

demoSalonName :: Text
demoSalonName = "Cabeleleila Leila"

demoHeadline :: Text
demoHeadline = "Marque um horário no salão"

demoDescription :: Text
demoDescription = "Corte, cor e unhas."

demoPhone :: Text
demoPhone = "1411111111"

demoAddress :: Text
demoAddress = "Avenida Castro Alves, 111, Marília"

demoOpenWeekdays :: [Int]
demoOpenWeekdays = [2 .. 6]

demoOpeningTime :: TimeOfDay
demoOpeningTime = TimeOfDay 9 0 0

demoClosingTime :: TimeOfDay
demoClosingTime = TimeOfDay 19 0 0

demoSlides :: [DemoSlide]
demoSlides =
  [ DemoSlide {photo = "haircut", description = "Mecha de cabelo sendo cortada com tesoura"},
    DemoSlide {photo = "gel-nails", description = "Manicure de luvas aplicando gel nas unhas de uma cliente"},
    DemoSlide {photo = "salon", description = "Bancada do salão com cadeiras brancas e espelho"}
  ]

demoServices :: [DemoService]
demoServices =
  [ DemoService {name = "Corte feminino", description = "Lavagem, corte e finalização", priceInCents = 8000, durationInMinutes = 60, status = Active, quantity = Nothing, photo = Nothing},
    DemoService {name = "Corte masculino", description = "Corte na tesoura ou na máquina", priceInCents = 4500, durationInMinutes = 40, status = Active, quantity = Nothing, photo = Just "haircut"},
    DemoService {name = "Escova", description = "Lavagem e escova lisa/modelada", priceInCents = 6000, durationInMinutes = 45, status = Active, quantity = Nothing, photo = Nothing},
    DemoService {name = "Coloração", description = "Aplicação de cor na raiz ou no cabelo todo", priceInCents = 18000, durationInMinutes = 120, status = Active, quantity = Nothing, photo = Nothing},
    DemoService {name = "Hidratação", description = "Máscara de tratamento para cabelos secos", priceInCents = 7000, durationInMinutes = 45, status = Active, quantity = Just 8, photo = Nothing},
    DemoService {name = "Manicure", description = "Lixamento, cutícula e esmalte", priceInCents = 3500, durationInMinutes = 45, status = Active, quantity = Nothing, photo = Just "manicure"},
    DemoService {name = "Unhas em gel", description = "Alongamento em gel", priceInCents = 12000, durationInMinutes = 90, status = Active, quantity = Just 5, photo = Just "gel-nails"},
    DemoService {name = "Barba", description = "Barba feita na navalha", priceInCents = 3000, durationInMinutes = 30, status = Active, quantity = Nothing, photo = Just "beard"},
    DemoService {name = "Penteado para festa", description = "Penteado preso ou semipreso para casamentos e formaturas", priceInCents = 15000, durationInMinutes = 90, status = Unavailable, quantity = Nothing, photo = Nothing},
    DemoService {name = "Progressiva", description = "Alisamento com duração média de três meses", priceInCents = 30000, durationInMinutes = 180, status = Inactive, quantity = Nothing, photo = Nothing}
  ]

demoProfessionals :: [DemoProfessional]
demoProfessionals =
  [ DemoProfessional
      { person = DemoPerson {name = "Leila Andrade", email = Just "leila@opensalon.test", phone = "14991110001"},
        accessRole = Admin,
        serviceNames = ["Corte feminino", "Escova", "Coloração", "Hidratação", "Penteado para festa", "Progressiva"]
      },
    DemoProfessional
      { person = DemoPerson {name = "Rosana Prado", email = Just "rosana@opensalon.test", phone = "14991110002"},
        accessRole = Staff,
        serviceNames = ["Corte feminino", "Escova", "Hidratação"]
      },
    DemoProfessional
      { person = DemoPerson {name = "Caio Menezes", email = Just "caio@opensalon.test", phone = "14991110003"},
        accessRole = Staff,
        serviceNames = ["Corte masculino", "Barba"]
      },
    DemoProfessional
      { person = DemoPerson {name = "Jussara Lopes", email = Just "jussara@opensalon.test", phone = "14991110004"},
        accessRole = Staff,
        serviceNames = ["Manicure", "Unhas em gel"]
      }
  ]

demoCustomers :: [DemoPerson]
demoCustomers =
  [ DemoPerson {name = "Bruna Tavares", email = Just "bruna@opensalon.test", phone = "14992220001"},
    DemoPerson {name = "Marcos Rocha", email = Just "marcos@opensalon.test", phone = "14992220002"},
    DemoPerson {name = "Patrícia Gomes", email = Just "patricia@opensalon.test", phone = "14992220003"},
    DemoPerson {name = "Renan Siqueira", email = Just "renan@opensalon.test", phone = "14992220004"},
    DemoPerson {name = "Dalva Nogueira", email = Nothing, phone = "1434110005"}
  ]

demoAppointments :: [DemoAppointment]
demoAppointments =
  [ finished "Bruna Tavares" "Leila Andrade" ["Coloração", "Escova"] (-6) (TimeOfDay 9 0 0),
    finished "Marcos Rocha" "Caio Menezes" ["Corte masculino", "Barba"] (-6) (TimeOfDay 10 0 0),
    finished "Dalva Nogueira" "Rosana Prado" ["Corte feminino"] (-5) (TimeOfDay 14 0 0),
    finished "Patrícia Gomes" "Jussara Lopes" ["Manicure"] (-4) (TimeOfDay 11 0 0),
    (finished "Renan Siqueira" "Caio Menezes" ["Corte masculino"] (-4) (TimeOfDay 15 0 0)) {serviceStatus = NoShow},
    finished "Patrícia Gomes" "Rosana Prado" ["Corte feminino", "Hidratação"] (-3) (TimeOfDay 9 30 0),
    finished "Bruna Tavares" "Jussara Lopes" ["Unhas em gel"] (-2) (TimeOfDay 13 0 0),
    finished "Marcos Rocha" "Caio Menezes" ["Barba"] (-1) (TimeOfDay 17 0 0),
    finished "Dalva Nogueira" "Leila Andrade" ["Escova"] (-1) (TimeOfDay 10 0 0),
    upcoming "Renan Siqueira" "Caio Menezes" ["Corte masculino", "Barba"] 1 (TimeOfDay 9 0 0),
    upcoming "Patrícia Gomes" "Leila Andrade" ["Coloração"] 1 (TimeOfDay 14 0 0),
    (upcoming "Bruna Tavares" "Rosana Prado" ["Corte feminino"] 3 (TimeOfDay 10 0 0)) {status = AppointmentStatusPending, notes = "Prefiro manter o comprimento."},
    (upcoming "Marcos Rocha" "Caio Menezes" ["Corte masculino"] 4 (TimeOfDay 16 0 0)) {status = AppointmentStatusPending}
  ]

finished :: Text -> Text -> [Text] -> Int -> TimeOfDay -> DemoAppointment
finished customerName professionalName serviceNames workingDaysFromToday startsAt =
  DemoAppointment {customerName, professionalName, serviceNames, workingDaysFromToday, startsAt, status = Confirmed, serviceStatus = Completed, notes = ""}

upcoming :: Text -> Text -> [Text] -> Int -> TimeOfDay -> DemoAppointment
upcoming customerName professionalName serviceNames workingDaysFromToday startsAt =
  (finished customerName professionalName serviceNames workingDaysFromToday startsAt) {serviceStatus = AppointmentServiceStatusPending}
