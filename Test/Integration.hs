module Main where

import IHP.Prelude
import System.Directory (getTemporaryDirectory)
import System.Environment (setEnv)
import Test.Hspec
import qualified Test.Integration.AccountSpec
import qualified Test.Integration.AdminSpec
import qualified Test.Integration.CatalogSpec
import qualified Test.Integration.CommandSpec
import qualified Test.Integration.CustomerSpec
import qualified Test.Integration.MailSpec
import Test.Integration.Mailbox (openMailbox)
import qualified Test.Integration.ReportSpec
import qualified Test.Integration.ScheduleSpec
import qualified Test.Integration.SchedulingSpec
import Test.Integration.Support (Scenario, withTemporarySalon)

main :: IO ()
main = do
  temporaryDirectory <- getTemporaryDirectory
  setEnv "IHP_STORAGE_DIR" (temporaryDirectory <> "/opensalon-tests/")
  openMailbox
  (hspec . withTemporarySalon) allTests

allTests :: SpecWith Scenario
allTests = do
  Test.Integration.AccountSpec.tests
  Test.Integration.AdminSpec.tests
  Test.Integration.CatalogSpec.tests
  Test.Integration.CommandSpec.tests
  Test.Integration.CustomerSpec.tests
  Test.Integration.MailSpec.tests
  Test.Integration.ReportSpec.tests
  Test.Integration.ScheduleSpec.tests
  Test.Integration.SchedulingSpec.tests
