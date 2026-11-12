module Main (main) where

import System.Exit (ExitCode (..), die)
import System.Process (readProcessWithExitCode)
import Test.Tasty (defaultMain, testGroup)

import qualified Elf.DumpSpec
import qualified Elf.ParserSpec
import qualified Indicators.StaticSpec
import qualified ReportSpec

main :: IO ()
main = buildFixtures *> defaultMain (testGroup "elf-audit" [ Elf.ParserSpec.tests, Elf.DumpSpec.tests, Indicators.StaticSpec.tests, ReportSpec.tests ])

buildFixtures :: IO ()
buildFixtures = readProcessWithExitCode "bash" ["test/fixtures/build.sh"] "" >>= reportFixtureBuild

reportFixtureBuild :: (ExitCode, String, String) -> IO ()
reportFixtureBuild (ExitSuccess, _, _) = pure ()
reportFixtureBuild (ExitFailure code, _, err) = die ("test/fixtures/build.sh failed (exit " <> show code <> "):\n" <> err)
