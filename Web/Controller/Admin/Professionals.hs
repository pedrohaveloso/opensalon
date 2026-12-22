module Web.Controller.Admin.Professionals where

import Application.Booking.Details
import Application.EmailConfirmation
import Web.Controller.Prelude
import Web.Form.ConflictWarning
import Web.Form.WeeklyHours
import Web.Mail.Delivery
import Web.View.Admin.Professionals.Edit
import Web.View.Admin.Professionals.Index
import Web.View.Admin.Professionals.New
import Web.View.Admin.Professionals.Schedule

instance Controller AdminProfessionalsController where
  beforeAction = requireAdmin

  action AdminProfessionalsAction = liveUpdates do
    profiles <- fetchProfessionalProfiles
    professionalServices <- query @ProfessionalService |> fetch
    services <- query @Service |> orderByAsc #name |> fetch
    schedules <- query @ProfessionalSchedule |> fetch
    ownProfessional <- fetchProfessionalOf currentUser

    render IndexView {profiles, professionalServices, services, schedules, canAddSelf = isNothing ownProfessional}
  action AdminNewProfessionalAction = do
    services <- query @Service |> orderByAsc #name |> fetch
    render NewView {user = newRecord, services, chosenServiceIds = []}
  action AdminCreateProfessionalAction = do
    services <- query @Service |> orderByAsc #name |> fetch

    newRecord @User
      |> set #accessRole Staff
      |> fillContact
      |> requireEmail
      |> validateEmailIsUnused
      >>= ifValid \case
        Left user -> render NewView {user, services, chosenServiceIds = submittedServiceIds}
        Right user -> do
          (user, professional) <- withTransaction do
            user <- user |> createRecord
            professional <- createProfessionalFor user
            replaceOfferedServices professional submittedServiceIds
            pure (user, professional)

          sendPasswordLink FirstAccess user
          setSuccessMessage "Profissional cadastrado."
          redirectTo (AdminEditProfessionalScheduleAction professional.id)
  action AdminCreateOwnProfessionalAction =
    fetchProfessionalOf currentUser >>= \case
      Just professional -> redirectTo (AdminEditProfessionalAction professional.id)
      Nothing -> do
        professional <- createProfessionalFor currentUser
        setSuccessMessage "Escolha os serviços que você faz."
        redirectTo (AdminEditProfessionalAction professional.id)
  action AdminEditProfessionalAction {professionalId} = do
    professional <- fetch professionalId
    user <- fetch professional.userId
    services <- query @Service |> orderByAsc #name |> fetch
    offers <- query @ProfessionalService |> filterWhere (#professionalId, professional.id) |> fetch

    render EditView {professional, user, services, chosenServiceIds = map (.serviceId) offers}
  action AdminUpdateProfessionalAction {professionalId} = do
    professional <- fetch professionalId
    originalUser <- fetch professional.userId
    services <- query @Service |> orderByAsc #name |> fetch

    originalUser
      |> fillContact
      |> requireEmail
      |> validateEmailIsUnused
      >>= ifValid \case
        Left user -> render EditView {professional, user, services, chosenServiceIds = submittedServiceIds}
        Right user -> do
          withTransaction do
            _ <- user |> discardLinksOfOldEmail originalUser |> updateRecord
            _ <- professional |> set #isActive (hasParam "isActive") |> updateRecord
            replaceOfferedServices professional submittedServiceIds

          sendLinkToNewEmail originalUser user
          setSuccessMessage "Profissional salvo."
          warnAboutConflicts
          redirectTo AdminProfessionalsAction
  action AdminEditProfessionalScheduleAction {professionalId} = do
    (professional, user) <- fetchProfessionalWithUser professionalId
    schedules <- query @ProfessionalSchedule |> filterWhere (#professionalId, professional.id) |> fetch
    let workingDays = workingDaysFrom (map hoursFromSchedule schedules)

    render ScheduleView {professional, user, workingDays, formError = Nothing}
  action AdminUpdateProfessionalScheduleAction {professionalId} = do
    (professional, user) <- fetchProfessionalWithUser professionalId
    let workingDays = submittedWorkingDays

    case validateWorkingDays workingDays of
      Left message -> render ScheduleView {professional, user, workingDays, formError = Just message}
      Right workingHours -> do
        replaceSchedules professional workingHours
        setSuccessMessage "Horários de trabalho salvos."
        warnAboutConflicts
        redirectTo AdminProfessionalsAction

fetchProfessionalWithUser :: (?modelContext :: ModelContext) => Id Professional -> IO (Professional, User)
fetchProfessionalWithUser professionalId = do
  professional <- fetch professionalId
  user <- fetch professional.userId
  pure (professional, user)

createProfessionalFor :: (?modelContext :: ModelContext) => User -> IO Professional
createProfessionalFor user =
  newRecord @Professional
    |> set #userId user.id
    |> createRecord

submittedServiceIds :: (?request :: Request) => [Id Service]
submittedServiceIds = nub (mapMaybe idFromText (paramList @Text "serviceIds"))

replaceOfferedServices :: (?modelContext :: ModelContext) => Professional -> [Id Service] -> IO ()
replaceOfferedServices professional serviceIds = do
  currentOffers <- query @ProfessionalService |> filterWhere (#professionalId, professional.id) |> fetch
  deleteRecords currentOffers

  forEach serviceIds \serviceId -> do
    newRecord @ProfessionalService
      |> set #professionalId professional.id
      |> set #serviceId serviceId
      |> createRecord
    pure ()

replaceSchedules :: (?modelContext :: ModelContext) => Professional -> [WorkingHours] -> IO ()
replaceSchedules professional workingHours = withTransaction do
  currentSchedules <- query @ProfessionalSchedule |> filterWhere (#professionalId, professional.id) |> fetch
  deleteRecords currentSchedules

  forEach workingHours \hours -> do
    newRecord @ProfessionalSchedule
      |> set #professionalId professional.id
      |> set #weekday hours.weekday
      |> set #opensAt hours.opensAt
      |> set #closesAt hours.closesAt
      |> createRecord
    pure ()

hoursFromSchedule :: ProfessionalSchedule -> WorkingHours
hoursFromSchedule schedule =
  WorkingHours {weekday = schedule.weekday, opensAt = schedule.opensAt, closesAt = schedule.closesAt}
