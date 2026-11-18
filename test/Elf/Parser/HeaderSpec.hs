module Elf.Parser.HeaderSpec (tests) where

import qualified Data.ByteString as BS
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import Elf.Parser (ParserErr (..), parseHeader)
import Elf.Parser.SpecSupport (RefHeaderFields (..), fixtureBinary, readelfHeaderFields)
import Elf.Types
import Fixtures (withFixtureElf)

realBinary :: FilePath
realBinary = "/bin/ls"

tests :: TestTree
tests = testGroup "parseHeader"
  [ testCase "matches readelf's header fields for a real binary" $ do
      bytes <- BS.readFile realBinary
      ref <- readelfHeaderFields realBinary
      case parseHeader bytes of
        Left err -> assertFailure ("expected Right, got Left " <> show err)
        Right hdr -> do
          ehType hdr @?= refType ref
          ehEntry hdr @?= refEntry ref
          ehPhOff hdr @?= refPhOff ref
          ehShOff hdr @?= refShOff ref
          ehFlags hdr @?= refFlags ref
          ehPhNum hdr @?= refPhNum ref
          ehShNum hdr @?= refShNum ref
          ehShStrNdx hdr @?= refShStrNdx ref

  , testCase "reads the position-independent baseline fixture as ET_DYN" $
      withFixtureElf "baseline" $ \elf -> ehType (elfHeader elf) @?= ET_DYN

  , testCase "rejects input shorter than the 64-byte header" $
      parseHeader (BS.replicate 10 0) @?= Left (TooShort 10)

  , testCase "rejects a non-ELF file (bad magic)" $
      parseHeader (BS.replicate 64 0) @?= Left BadMagic

  , testCase "rejects ELF32 (unsupported class)" $ do
      bytes <- BS.readFile fixtureBinary
      let elf32Class = BS.take 4 bytes <> BS.singleton 1 <> BS.drop 5 bytes
      parseHeader elf32Class @?= Left (UnsupportedClass 1)

  , testCase "rejects big-endian ELF (unsupported data encoding)" $ do
      bytes <- BS.readFile fixtureBinary
      let bigEndian = BS.take 5 bytes <> BS.singleton 2 <> BS.drop 6 bytes
      parseHeader bigEndian @?= Left (UnsupportedData 2)
  ]
