module Web.View.Admin.Closures.Index where

import Application.Booking.Details
import Web.View.Prelude

data IndexView = IndexView
  { closures :: [Closure],
    profiles :: [ProfessionalProfile]
  }

instance View IndexView where
  beforeRender _ = setTitle "Folgas"

  html IndexView {closures, profiles} =
    [hsx|
      {pageHeader "Folgas e feriados" newClosureLink}
      {if null closures then noClosures else closureList}
    |]
    where
      newClosureLink = [hsx|<a href={AdminNewClosureAction} class="btn btn-primary">Nova folga</a>|]
      noClosures = emptyState "Nenhuma folga marcada" newClosureLink

      closureList =
        [hsx|
          <ul class="divide-y divide-base-300 rounded-box border border-base-300 bg-base-100">
            {forEach closures renderClosure}
          </ul>
        |]

      renderClosure closure =
        [hsx|
          <li class="flex flex-wrap items-center gap-x-6 gap-y-3 p-5">
            <div class="min-w-56 flex-1">
              <p class="font-semibold">{ownerOf closure}</p>
              <p>De {formatDate closure.startsAt.localDay}, {formatHour closure.startsAt}, até {formatDate closure.endsAt.localDay}, {formatHour closure.endsAt}</p>
              {when (closure.reason /= "") reason}
            </div>
            {actionButton (pathTo (AdminDeleteClosureAction closure.id)) "btn-surface btn-sm" "Remover"}
          </li>
        |]
        where
          reason = [hsx|<p class="muted">{closure.reason}</p>|]

      ownerOf closure =
        profiles
          |> find (\profile -> Just profile.professional.id == closure.professionalId)
          |> maybe "Salão inteiro" (.user.name)
