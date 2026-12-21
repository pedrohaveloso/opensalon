module Web.View.Admin.Professionals.Index where

import Application.Account (hasPassword)
import Application.Booking.Details
import Web.View.Prelude

data IndexView = IndexView
  { profiles :: [ProfessionalProfile],
    professionalServices :: [ProfessionalService],
    services :: [Service],
    schedules :: [ProfessionalSchedule],
    canAddSelf :: Bool
  }

instance View IndexView where
  beforeRender _ = setTitle "Profissionais"

  html IndexView {profiles, professionalServices, services, schedules, canAddSelf} =
    [hsx|
      {pageHeader "Profissionais" actions}
      {if null profiles then noProfessionals else professionalList}
    |]
    where
      actions =
        [hsx|
          {when canAddSelf addSelfButton}
          <a href={AdminNewProfessionalAction} class="btn btn-primary">Novo profissional</a>
        |]

      addSelfButton = actionButton (pathTo AdminCreateOwnProfessionalAction) "btn-surface" "Eu também atendo"
      noProfessionals = emptyState "Nenhum profissional cadastrado" mempty

      professionalList =
        [hsx|
          <ul class="divide-y divide-base-300 rounded-box border border-base-300 bg-base-100">
            {forEach profiles renderProfile}
          </ul>
        |]

      renderProfile profile =
        [hsx|
          <li class="flex flex-wrap items-center gap-x-6 gap-y-3 p-5">
            <div class="min-w-56 flex-1">
              <p class="flex flex-wrap items-center gap-2 font-semibold">
                {profile.user.name}
                {unless profile.professional.isActive inactiveTag}
              </p>
              <p class="muted">{offeredServicesOf profile}</p>
              <p class="muted text-sm">{workingDaysOf profile}</p>
            </div>

            {unless (hasPassword profile.user) (accessLinkButton profile.user)}
            <a href={AdminEditProfessionalScheduleAction profile.professional.id} class="btn btn-surface btn-sm">Horários</a>
            <a href={AdminEditProfessionalAction profile.professional.id} class="btn btn-surface btn-sm">Editar</a>
          </li>
        |]

      inactiveTag = [hsx|<span class="tag bg-base-300">Inativo</span>|]
      accessLinkButton user = actionButton (pathTo (AdminSendAccessLinkAction user.id)) "btn-surface btn-sm" "Reenviar acesso"

      offeredServicesOf profile =
        services
          |> filter (\service -> any (\offer -> offer.serviceId == service.id && offer.professionalId == profile.professional.id) professionalServices)
          |> map (.name)
          |> intercalate ", "
          |> orElse "Nenhum serviço escolhido"

      workingDaysOf profile =
        schedules
          |> filter (\schedule -> schedule.professionalId == profile.professional.id)
          |> sortOn (.weekday)
          |> map (\schedule -> shortWeekdayName (toEnum schedule.weekday))
          |> intercalate ", "
          |> orElse "Sem horários de trabalho"

orElse :: Text -> Text -> Text
orElse fallback text = if text == "" then fallback else text
