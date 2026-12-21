module Web.View.Admin.Professionals.Edit where

import Web.View.Component.Account
import Web.View.Component.ProfessionalForm
import Web.View.Prelude

data EditView = EditView
  { professional :: Professional,
    user :: User,
    services :: [Service],
    chosenServiceIds :: [Id Service]
  }

instance View EditView where
  beforeRender _ = setTitle "Editar profissional"

  html EditView {professional, user, services, chosenServiceIds} =
    [hsx|
      {backLink (pathTo AdminProfessionalsAction) "Profissionais"}
      {pageHeader "Editar profissional" scheduleLink}
      {renderForm professional user services chosenServiceIds}
    |]
    where
      scheduleLink = [hsx|<a href={AdminEditProfessionalScheduleAction professional.id} class="btn btn-surface">Horários de trabalho</a>|]

renderForm :: Professional -> User -> [Service] -> [Id Service] -> Html
renderForm professional user services chosenServiceIds =
  formFor'
    user
    (pathTo (AdminUpdateProfessionalAction professional.id))
    [hsx|
      <div class="panel grid gap-5">
        {contactFields True mempty}
        {renderServiceChoices services chosenServiceIds}

        <label class="flex min-h-11 items-center gap-3">
          <input type="checkbox" name="isActive" checked={professional.isActive} class="checkbox checkbox-primary"/>
          Ativo (recebe novos agendamentos e acessa a própria agenda)
        </label>

        <div>{submitButton {label = "Salvar profissional"}}</div>
      </div>
    |]
