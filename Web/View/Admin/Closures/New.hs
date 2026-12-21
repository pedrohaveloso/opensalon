module Web.View.Admin.Closures.New where

import Application.Booking.Details
import Web.View.Prelude

data NewView = NewView
  { profiles :: [ProfessionalProfile],
    startsAt :: Text,
    endsAt :: Text,
    reason :: Text,
    professionalId :: Maybe (Id Professional),
    formError :: Maybe Text
  }

instance View NewView where
  beforeRender _ = setTitle "Nova folga"

  html NewView {profiles, startsAt, endsAt, reason, professionalId, formError} =
    [hsx|
      {backLink (pathTo AdminClosuresAction) "Folgas e feriados"}
      {pageHeader "Nova folga" mempty}
      {errorAlert formError}

      <form method="POST" action={AdminCreateClosureAction} class="panel grid gap-4">
        <div>
          <label for="professionalId" class="field-label">Quem não atende</label>
          <select id="professionalId" name="professionalId" class="select w-full">
            <option value="">Salão inteiro</option>
            {forEach profiles renderOption}
          </select>
        </div>

        <div class="grid gap-4 sm:grid-cols-2">
          <div>
            <label for="startsAt" class="field-label">Início</label>
            <input id="startsAt" type="datetime-local" name="startsAt" value={startsAt} required="required" class="input w-full"/>
          </div>
          <div>
            <label for="endsAt" class="field-label">Fim</label>
            <input id="endsAt" type="datetime-local" name="endsAt" value={endsAt} required="required" class="input w-full"/>
          </div>
        </div>

        <div>
          <label for="reason" class="field-label">Motivo (opcional)</label>
          <input id="reason" type="text" name="reason" value={reason} maxlength={tshow maximumReasonLength} class="input w-full"/>
        </div>

        <div><button type="submit" class="btn btn-primary">Salvar folga</button></div>
      </form>
    |]
    where
      renderOption profile =
        [hsx|
          <option value={tshow profile.professional.id} selected={Just profile.professional.id == professionalId}>
            {profile.user.name}
          </option>
        |]
