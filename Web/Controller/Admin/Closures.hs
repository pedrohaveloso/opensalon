module Web.Controller.Admin.Closures where

import Application.Booking.Details
import Application.Clock
import qualified Data.Text as Text
import Web.Controller.Prelude
import Web.Form.ConflictWarning
import Web.View.Admin.Closures.Index
import Web.View.Admin.Closures.New

instance Controller AdminClosuresController where
  beforeAction = requireAdmin

  action AdminClosuresAction = autoRefresh do
    now <- currentSalonTime
    closures <- query @Closure |> filterWhereGreaterThan (#endsAt, now) |> orderByAsc #startsAt |> fetch
    profiles <- fetchProfessionalProfiles
    render IndexView {closures, profiles}
  action AdminNewClosureAction = do
    profiles <- fetchProfessionalProfiles
    render NewView {profiles, startsAt = "", endsAt = "", reason = "", professionalId = Nothing, formError = Nothing}
  action AdminCreateClosureAction = do
    profiles <- fetchProfessionalProfiles
    let startsAt = paramOrDefault @Text "" "startsAt"
    let endsAt = paramOrDefault @Text "" "endsAt"
    let reason = Text.strip (paramOrDefault "" "reason")
    let professionalId = submittedId "professionalId"
    let refuse message = render NewView {profiles, startsAt, endsAt, reason, professionalId, formError = Just message}

    case (parseDateTime startsAt, parseDateTime endsAt) of
      _ | Text.length reason > maximumReasonLength -> refuse ("Motivo: use no máximo " <> tshow maximumReasonLength <> " caracteres.")
      (Just start, Just end) | start < end -> do
        newRecord @Closure
          |> set #professionalId professionalId
          |> set #startsAt start
          |> set #endsAt end
          |> set #reason reason
          |> createRecord

        setSuccessMessage "Folga salva."
        warnAboutConflicts
        redirectTo AdminClosuresAction
      _ -> refuse "O fim precisa ser depois do início."
  action AdminDeleteClosureAction {closureId} = do
    closure <- fetch closureId
    deleteRecord closure
    setSuccessMessage "Folga removida."
    redirectTo AdminClosuresAction
