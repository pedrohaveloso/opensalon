module Application.Helper.Controller where

import Application.Account (isTeamSignedIn)
import Application.Booking.Period
import Application.Helper.Format (parseDate)
import qualified Control.Exception as Exception
import qualified Data.ByteString as ByteString
import qualified Data.ByteString.Lazy as LazyByteString
import qualified Data.Text as Text
import qualified Data.UUID as UUID
import Generated.Types
import IHP.ControllerPrelude
import IHP.LoginSupport.Types (HasNewSessionUrl (..))
import qualified Network.Wai as Wai
import System.Log.FastLogger (toLogStr)
import Web.Types ()

homePathOf :: User -> Text
homePathOf user = case user.accessRole of
  Admin -> "/admin"
  Staff -> "/schedule"
  Customer -> "/appointment"

requireLogin :: (?request :: Request, ?respond :: Respond) => IO ()
requireLogin =
  when (isNothing (currentUserOrNothing @User)) do
    setErrorMessage "Entre na sua conta ou cadastre-se para continuar."
    setSession "IHP.LoginSupport.redirectAfterLogin" requestedPage
    earlyReturn (redirectToPath (newSessionUrl (Proxy @User)))
  where
    requestedPage :: Text
    requestedPage = cs (Wai.rawPathInfo ?request <> Wai.rawQueryString ?request)

requireAdmin :: (?request :: Request, ?respond :: Respond) => IO ()
requireAdmin = do
  requireLogin
  accessDeniedUnless ((currentUser @User).accessRole == Admin)

requireCustomer :: (?request :: Request, ?respond :: Respond) => IO ()
requireCustomer = do
  requireLogin
  when isTeamSignedIn do
    setErrorMessage "Só clientes podem agendar pelo site."
    earlyReturn (redirectToPath (homePathOf currentUser))

keepStaffInPanel :: (?request :: Request, ?respond :: Respond) => IO ()
keepStaffInPanel =
  forEach (currentUserOrNothing @User) \user ->
    when (user.accessRole == Staff) (earlyReturn (redirectToPath (homePathOf user)))

pageAfterLogin :: (?request :: Request) => User -> IO Text
pageAfterLogin user = do
  requestedPage <- getSessionAndClear "IHP.LoginSupport.redirectAfterLogin"
  pure (fromMaybe (homePathOf user) (find (belongsTo user) requestedPage))

belongsTo :: User -> Text -> Bool
belongsTo user page = case user.accessRole of
  Admin -> isIn "/admin" || isIn "/schedule"
  Staff -> isIn "/schedule"
  Customer -> not (isIn "/admin" || isIn "/schedule")
  where
    isIn area = area `Text.isPrefixOf` page

fetchProfessionalOf :: (?modelContext :: ModelContext) => User -> IO (Maybe Professional)
fetchProfessionalOf user =
  query @Professional
    |> filterWhere (#userId, user.id)
    |> fetchOneOrNothing

data ImageUpload
  = NoImage
  | InvalidImage Text
  | StoredImages [Text]

maximumImageSizeInBytes :: Int64
maximumImageSizeInBytes = 5 * 1024 * 1024

storeUploadedImages :: (?request :: Request) => ByteString -> Text -> IO ImageUpload
storeUploadedImages fieldName directory
  | null files = pure NoImage
  | not (all (isImage . (.fileContent)) files) = pure (InvalidImage "Envie imagens nos formatos JPG, PNG ou WebP.")
  | any isTooLarge files = pure (InvalidImage "Cada imagem pode ter no máximo 5 MB.")
  | otherwise = do
      let ?context = ?request
      storedFiles <- forM files (`storeFile` directory)
      pure (StoredImages (map (.url) storedFiles))
  where
    files = filter (not . LazyByteString.null . (.fileContent)) (filesByName fieldName)
    isTooLarge file = LazyByteString.length file.fileContent > maximumImageSizeInBytes

isImage :: LazyByteString.ByteString -> Bool
isImage content = isJpeg || isPng || isWebp
  where
    isJpeg = LazyByteString.pack [0xFF, 0xD8, 0xFF] `LazyByteString.isPrefixOf` content
    isPng = LazyByteString.pack [0x89, 0x50, 0x4E, 0x47] `LazyByteString.isPrefixOf` content
    isWebp = "RIFF" `LazyByteString.isPrefixOf` content && LazyByteString.take 4 (LazyByteString.drop 8 content) == "WEBP"

submittedId :: forall table. (?request :: Request, PrimaryKey table ~ UUID) => ByteString -> Maybe (Id' table)
submittedId name = idFromText (paramOrDefault "" name)

idFromText :: forall table. (PrimaryKey table ~ UUID) => Text -> Maybe (Id' table)
idFromText text = Id <$> UUID.fromText text

submittedPeriod :: (?request :: Request) => Period
submittedPeriod =
  Period
    { firstDay = parseDate (paramOrDefault "" "from"),
      lastDay = parseDate (paramOrDefault "" "to")
    }

deleteStoredImage :: (?request :: Request) => Text -> IO ()
deleteStoredImage url = do
  let ?context = ?request
  let path = url |> Text.replace storageBaseUrl "" |> Text.dropWhile (== '/')

  removal <- Exception.try (removeFileFromStorage StoredFile {path, url})

  case removal of
    Left (exception :: SomeException) -> ?request.frameworkConfig.logger (toLogStr ("Falha ao apagar a imagem: " <> tshow exception <> "\n"))
    Right _ -> pure ()
  where
    storageBaseUrl = if "http" `Text.isPrefixOf` url then storagePrefix else "/"

isPanelRequest :: (?request :: Request) => Bool
isPanelRequest = isIn "/admin" || isIn "/schedule" || (isTeamSignedIn && isIn "/profile")
  where
    isIn area = area `ByteString.isPrefixOf` Wai.rawPathInfo ?request
