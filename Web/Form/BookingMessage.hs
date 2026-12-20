module Web.Form.BookingMessage where

import Application.Booking.Scheduling
import IHP.Prelude

bookingErrorMessage :: BookingError -> Text
bookingErrorMessage = \case
  NoServiceChosen -> "Escolha pelo menos um serviço."
  ServiceNotBookable name -> "O serviço " <> name <> " não está mais disponível."
  TimeNotAvailable -> timeTakenMessage
  AppointmentAlreadyStarted -> "Não dá para alterar um agendamento que já começou ou foi cancelado."
  AppointmentNotPending -> "Só dá para confirmar agendamentos pendentes."
  AppointmentNotConfirmed -> "Confirme o agendamento antes de atualizar os serviços."
  ServiceAlreadyCancelled -> "Esse serviço já foi cancelado."

timeTakenMessage :: Text
timeTakenMessage = "Esse horário acabou de ser ocupado."
