module Fixtures (craftedFixtures, withFixtureElf) where

import qualified Data.ByteString as BS
import Test.Tasty.HUnit (Assertion, assertFailure)

import Elf.Parser (parseElf)
import Elf.Types (ElfFile)

craftedFixtures :: [String]
craftedFixtures =
  [ "baseline", "selfmod", "combo", "entry_data", "dropper", "packed", "stripped", "rpath_hijack", "combined_bin" ]

withFixtureElf :: String -> (ElfFile -> Assertion) -> Assertion
withFixtureElf name check =
  BS.readFile ("test/fixtures/" <> name <> ".out")
    >>= either (\err -> assertFailure (name <> ": expected Right, got Left " <> show err)) check . parseElf
