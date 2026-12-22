module Application.Session where

import qualified Control.Exception as Exception
import qualified Data.Vault.Lazy as Vault
import Generated.Types
import IHP.ControllerPrelude
import IHP.LoginSupport.Middleware
import IHP.TypedSql (sqlQueryTyped, typedSql)
import qualified Network.Wai as Wai
import Web.Types ()

data SessionEnded = SessionEnded
  deriving (Show)

instance Exception SessionEnded where
  displayException SessionEnded = "A sessão foi encerrada em outro dispositivo."

sessionVersionKey :: ByteString
sessionVersionKey = "sessionVersion"

startSession :: (?request :: Request) => User -> IO ()
startSession user = do
  login user
  setSession sessionVersionKey user.sessionVersion

endAllSessions :: (?modelContext :: ModelContext) => User -> IO ()
endAllSessions user = do
  _ <- user |> incrementField #sessionVersion |> updateRecord
  pure ()

sessionMiddleware :: Wai.Middleware
sessionMiddleware = authMiddleware @User . ignoreEndedSession

ignoreEndedSession :: Wai.Middleware
ignoreEndedSession app request respond = do
  let ?request = request

  case currentUserOrNothing @User of
    Nothing -> app request respond
    Just user -> do
      version <- getSession sessionVersionKey
      app (if version == Just user.sessionVersion then request else withoutUser request) respond

withoutUser :: Wai.Request -> Wai.Request
withoutUser request =
  request
    { Wai.vault =
        request.vault
          |> Vault.insert currentUserVaultKey Nothing
          |> Vault.insert currentUserIdVaultKey Nothing
    }

liveUpdates ::
  (?theAction :: action, Controller action, ?modelContext :: ModelContext, ?request :: Request, ?respond :: Respond) =>
  ((?modelContext :: ModelContext, ?request :: Request, ?respond :: Respond) => IO ResponseReceived) ->
  IO ResponseReceived
liveUpdates renderPage = autoRefresh do
  forEach (currentUserOrNothing @User) requireOpenSession
  renderPage

requireOpenSession :: (?modelContext :: ModelContext) => User -> IO ()
requireOpenSession user = do
  let userId = user.id

  versions <-
    sqlQueryTyped
      [typedSql|
        SELECT session_version
        FROM users
        WHERE id = ${userId}
      |]

  unless (versions == [user.sessionVersion]) (Exception.throwIO SessionEnded)
