module Main where

import IHP.Prelude
import Test.Hspec
import qualified Test.Unit.FormatSpec
import qualified Test.Unit.ThemeSpec

main :: IO ()
main = hspec do
  Test.Unit.FormatSpec.tests
  Test.Unit.ThemeSpec.tests
