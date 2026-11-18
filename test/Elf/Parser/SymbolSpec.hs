{-# LANGUAGE OverloadedStrings #-}

module Elf.Parser.SymbolSpec (tests) where

import Data.Binary.Put (putWord16le, putWord32le, putWord64le, putWord8, runPut)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.List (find, partition)
import Data.Word (Word16, Word32, Word64, Word8)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import Elf.Parser (ParserErr (..), parseSymbols)
import Elf.Parser.SpecSupport (defaultSectionHeader, fixtureBinary, readelfEntryCounts, sectionIndexed)
import Elf.Types
import Fixtures (withFixtureElf)

tests :: TestTree
tests = testGroup "parseSymbols"
  [ testCase "reads .dynsym and .symtab of the baseline fixture" $
      withFixtureElf "baseline" $ \elf -> do
        counts <- readelfEntryCounts ["--syms"] fixtureBinary
        let (dynamic, static) = partition symIsDynamic (symbols elf)
        [length dynamic, length static] @?= counts

        take 1 dynamic @?= [nullSymbol True]
        take 1 static @?= [nullSymbol False]

        find ((== "__libc_start_main") . symName) dynamic @?= Just Symbol
          { symName      = "__libc_start_main"
          , symValue     = 0
          , symSize      = 0
          , symBind      = STB_GLOBAL
          , symType      = STT_FUNC
          , symShndx     = SHN_UNDEF
          , symIsDynamic = True
          }

  , testCase "places main inside .text of the baseline fixture" $
      withFixtureElf "baseline" $ \elf ->
        case (find ((== "main") . symName) (filter (not . symIsDynamic) (symbols elf)), sectionIndexed ".text" elf) of
          (Just mainSym, Just (textIndex, text)) -> do
            (symBind mainSym, symType mainSym) @?= (STB_GLOBAL, STT_FUNC)
            symShndx mainSym @?= SHN_INDEX (fromIntegral textIndex)
            (shAddr text <= symValue mainSym && symValue mainSym < shAddr text + shSize text) @?= True
            (symSize mainSym > 0) @?= True
          other -> assertFailure ("expected main and .text, got " <> show other)

  , testCase "reports no symbols when there are no section headers" $
      parseSymbols [] @?= Right []

  , testCase "reports no symbols when no section is a symbol table" $
      parseSymbols [defaultSectionHeader, stringTable "\0"] @?= Right []

  , testCase "decodes binding and type from st_info" $
      parseSymbols [defaultSectionHeader, stringTable "\0var\0", symbolTable SHT_SYMTAB 1 (symbolEntry 1 0x21 3 0x4000 8)]
        @?= Right [Symbol
          { symName      = "var"
          , symValue     = 0x4000
          , symSize      = 8
          , symBind      = STB_WEAK
          , symType      = STT_OBJECT
          , symShndx     = SHN_INDEX 3
          , symIsDynamic = False
          }]

  , testCase "keeps unknown binding/type values and marks .dynsym symbols as dynamic" $
      map (\s -> (symBind s, symType s, symIsDynamic s))
        <$> parseSymbols [defaultSectionHeader, stringTable "\0", symbolTable SHT_DYNSYM 1 (symbolEntry 0 0xad 0 0 0)]
        @?= Right [(STB_OTHER 10, STT_OTHER 13, True)]

  , testCase "ignores a trailing partial entry" $
      length <$> parseSymbols [defaultSectionHeader, stringTable "\0", symbolTable SHT_SYMTAB 1 (symbolEntry 0 0 0 0 0 <> BS.replicate 10 0)]
        @?= Right 1

  , testCase "rejects a symbol table whose sh_link is past the section list" $
      parseSymbols [symbolTable SHT_SYMTAB 5 (symbolEntry 0 0 0 0 0)] @?= Left (SymbolTableLinkInvalid 0)

  , testCase "rejects a symbol table whose sh_link is not a string table" $
      parseSymbols [defaultSectionHeader, symbolTable SHT_SYMTAB 0 (symbolEntry 0 0 0 0 0)] @?= Left (SymbolTableLinkInvalid 1)

  , testCase "rejects a symbol name offset past the end of its string table" $
      parseSymbols [defaultSectionHeader, stringTable "\0", symbolTable SHT_SYMTAB 1 (symbolEntry 0 0 0 0 0 <> symbolEntry 50 0 0 0 0)]
        @?= Left (MalformedSymbolName 2 1)

  , testCase "rejects a symbol name that is not valid UTF-8" $
      parseSymbols [defaultSectionHeader, stringTable (BS.pack [0, 0xff, 0]), symbolTable SHT_SYMTAB 1 (symbolEntry 1 0 0 0 0)]
        @?= Left (MalformedSymbolName 2 0)
  ]

nullSymbol :: Bool -> Symbol
nullSymbol isDynamic = Symbol
  { symName      = ""
  , symValue     = 0
  , symSize      = 0
  , symBind      = STB_LOCAL
  , symType      = STT_NOTYPE
  , symShndx     = SHN_UNDEF
  , symIsDynamic = isDynamic
  }

stringTable :: BS.ByteString -> SectionHeader
stringTable bytes = defaultSectionHeader { shType = SHT_STRTAB, shContents = bytes }

symbolTable :: SectionType -> Word32 -> BS.ByteString -> SectionHeader
symbolTable sectionType link entries = defaultSectionHeader { shType = sectionType, shLink = link, shContents = entries }

symbolEntry :: Word32 -> Word8 -> Word16 -> Word64 -> Word64 -> BS.ByteString
symbolEntry stName stInfo stShndx stValue stSize = BSL.toStrict $ runPut $ do
  putWord32le stName
  putWord8 stInfo
  putWord8 0           -- st_other
  putWord16le stShndx
  putWord64le stValue
  putWord64le stSize
