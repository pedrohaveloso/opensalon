module Main where

import IHP.Prelude
import Test.Hspec
import qualified Test.Unit.AvailabilitySpec
import qualified Test.Unit.FormatSpec
import qualified Test.Unit.RulesSpec
import qualified Test.Unit.ThemeSpec

main :: IO ()
main = hspec do
  Test.Unit.AvailabilitySpec.tests
  Test.Unit.RulesSpec.tests
  Test.Unit.FormatSpec.tests
  Test.Unit.ThemeSpec.tests
