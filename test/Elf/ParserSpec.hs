module Elf.ParserSpec (tests) where

import Control.Exception (SomeException, evaluate, try)
import Control.Monad (filterM)
import qualified Data.ByteString as BS
import Data.Foldable (traverse_)
import qualified Data.Text as T
import System.Directory (doesFileExist, listDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import Elf.Parser (ParserErr (..), parseElf)
import qualified Elf.Parser.DynamicSpec
import qualified Elf.Parser.HeaderSpec
import qualified Elf.Parser.OverlaySpec
import qualified Elf.Parser.ProgramHeaderSpec
import qualified Elf.Parser.SectionHeaderSpec
import qualified Elf.Parser.SymbolSpec
import Elf.Types

tests :: TestTree
tests = testGroup "Elf.Parser"
  [ Elf.Parser.HeaderSpec.tests
  , Elf.Parser.ProgramHeaderSpec.tests
  , Elf.Parser.SectionHeaderSpec.tests
  , Elf.Parser.DynamicSpec.tests
  , Elf.Parser.SymbolSpec.tests
  , Elf.Parser.OverlaySpec.tests
  , elfFileTests
  ]

elfFileTests :: TestTree
elfFileTests = testGroup "parseElf"
  [ testCase "propagates a header error" $
      parseElf (BS.replicate 10 0) @?= Left (TooShort 10)

  , testCase "never crashes on a corpus of real system binaries" $ do
      corpus <- systemBinaries
      length corpus > 20 @?= True
      traverse_ assertParseTotal corpus

  , testCase "keeps table lengths consistent with the header on a corpus" $ do
      corpus <- systemBinaries
      traverse_ assertTableLengths corpus
  ]

systemBinaries :: IO [FilePath]
systemBinaries = take 100 <$> (listDirectory "/usr/bin" >>= filterM doesFileExist . map ("/usr/bin/" <>))

assertParseTotal :: FilePath -> IO ()
assertParseTotal path = do
  bytes <- BS.readFile path
  outcome <- try (evaluate (summarize (parseElf bytes)))
  case outcome of
    Left err -> assertFailure (path <> " raised " <> show (err :: SomeException))
    Right _ -> pure ()
  where
    summarize = either (length . show) elfFileSize

elfFileSize :: ElfFile -> Int
elfFileSize elf = length (progHeaders elf) + length (sectHeaders elf) + length (dynEntries elf)
  + sum (map (T.length . symName) (symbols elf))
  + maybe 0 (BS.length . overlayContents) (overlay elf)

assertTableLengths :: FilePath -> IO ()
assertTableLengths path = do
  bytes <- BS.readFile path
  case parseElf bytes of
    Left _ -> pure ()
    Right elf -> do
      length (progHeaders elf) @?= fromIntegral (ehPhNum (elfHeader elf))
      length (sectHeaders elf) @?= fromIntegral (ehShNum (elfHeader elf))
