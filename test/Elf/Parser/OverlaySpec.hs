module Elf.Parser.OverlaySpec (tests) where

import qualified Data.ByteString as BS
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import Elf.Parser (detectOverlay, parseElf)
import Elf.Parser.SpecSupport (defaultHeader, defaultProgramHeader, defaultSectionHeader, fixtureBinary)
import Elf.Types
import Fixtures (withFixtureElf)

tests :: TestTree
tests = testGroup "detectOverlay"
  [ testCase "reports no overlay for the baseline fixture" $
      withFixtureElf "baseline" $ \elf -> overlay elf @?= Nothing

  , testCase "reports bytes appended past the section header table" $ do
      bytes <- BS.readFile fixtureBinary
      let appended = BS.replicate 100 0x41
      overlay <$> parseElf (bytes <> appended) @?= Right (Just OverlayInfo
        { overlayOffset   = fromIntegral (BS.length bytes)
        , overlaySize     = 100
        , overlayContents = appended
        })

  , testCase "counts the ELF header itself as mapped when a binary has no tables" $
      detectOverlay defaultHeader [] [] (BS.replicate 64 0) @?= Nothing

  , testCase "reports bytes appended to a binary with no tables" $
      detectOverlay defaultHeader [] [] (BS.replicate 70 0x41) @?= Just OverlayInfo
        { overlayOffset   = 64
        , overlaySize     = 6
        , overlayContents = BS.replicate 6 0x41
        }

  , testCase "measures the program header table even with no sections" $
      detectOverlay (defaultHeader { ehPhOff = 0, ehPhNum = 1 }) [] [] (BS.replicate 56 0) @?= Nothing

  , testCase "reports trailing bytes past the last segment of a sectionless binary" $
      detectOverlay (defaultHeader { ehPhOff = 0, ehPhNum = 1 })
        [defaultProgramHeader { phType = PT_LOAD, phOffset = 56, phFileSz = 10 }] [] (BS.replicate 70 0)
        @?= Just OverlayInfo
          { overlayOffset   = 66
          , overlaySize     = 4
          , overlayContents = BS.replicate 4 0
          }

  , testCase "ignores the file size claimed by an SHT_NOBITS section" $
      detectOverlay defaultHeader []
        [ defaultSectionHeader { shType = SHT_PROGBITS, shOffset = 0, shSize = 10 }
        , defaultSectionHeader { shType = SHT_NOBITS, shOffset = 0, shSize = 1000 }
        ]
        (BS.replicate 10 0)
        @?= Nothing
  ]
