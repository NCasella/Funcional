{-# LANGUAGE OverloadedStrings #-}

module Elf.Parser.DynamicSpec (tests) where

import Data.Binary.Put (putWord64le, runPut)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.Foldable (traverse_)
import Data.List (find)
import Data.Word (Word64)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import Elf.Parser (parseDynamicEntries)
import Elf.Parser.SpecSupport (defaultProgramHeader, fixtureBinary, readelfEntryCounts, sectionNamed)
import Elf.Types
import Fixtures (withFixtureElf)

tests :: TestTree
tests = testGroup "parseDynamicEntries" [ entryTests, stringResolutionTests ]

entryTests :: TestTree
entryTests = testGroup "entries"
  [ testCase "reads .dynamic entries of the baseline fixture, excluding the DT_NULL terminator" $
      withFixtureElf "baseline" $ \elf -> do
        counts <- readelfEntryCounts ["-d"] fixtureBinary
        map (+ 1) [length (dynEntries elf)] @?= counts
        filter ((== DT_NULL) . dynTag) (dynEntries elf) @?= []
        dynamicValue DT_NEEDED elf @?= Just (DynString "libc.so.6")
        any (isOtherTag . dynTag) (dynEntries elf) @?= True

  , testCase "points each address tag at the section it names" $
      withFixtureElf "baseline" $ \elf -> do
        dynamicValue DT_INIT_ARRAY elf   @?= sectionField shAddr ".init_array" elf
        dynamicValue DT_INIT_ARRAYSZ elf @?= sectionField shSize ".init_array" elf
        dynamicValue DT_FINI_ARRAY elf   @?= sectionField shAddr ".fini_array" elf
        dynamicValue DT_FINI_ARRAYSZ elf @?= sectionField shSize ".fini_array" elf
        dynamicValue DT_GNU_HASH elf     @?= sectionField shAddr ".gnu.hash" elf
        dynamicValue DT_STRTAB elf       @?= sectionField shAddr ".dynstr" elf
        dynamicValue DT_SYMTAB elf       @?= sectionField shAddr ".dynsym" elf

  , testCase "reports no dynamic entries for a statically-linked (no PT_DYNAMIC) binary" $
      parseDynamicEntries [defaultProgramHeader { phType = PT_LOAD }] @?= []
  ]

stringResolutionTests :: TestTree
stringResolutionTests = testGroup "string resolution"
  [ testCase "resolves DT_NEEDED, DT_RPATH and DT_RUNPATH through the DT_STRTAB string table" $
      resolveDynamicValues [stringTableLoad] [(dtStrtab, stringTableVAddr), (dtNeeded, 7), (dtRpath, 1), (dtRunpath, 1)]
        @?= [DynNumber stringTableVAddr, DynString "libc.so.6", DynString "./lib", DynString "./lib"]

  , testCase "keeps numeric tags as numbers" $
      resolveDynamicValues [stringTableLoad] [(dtStrtab, stringTableVAddr), (dtInitArraySz, 8)]
        @?= [DynNumber stringTableVAddr, DynNumber 8]

  , testCase "translates the string table address relative to the PT_LOAD that covers it" $
      resolveDynamicValues [decoyLoad, stringTableLoad] [(dtStrtab, stringTableVAddr), (dtRpath, 1)]
        @?= [DynNumber stringTableVAddr, DynString "./lib"]

  , testCase "leaves a string tag unresolved when there is no DT_STRTAB" $
      resolveDynamicValues [stringTableLoad] [(dtRpath, 1)] @?= [DynUnresolved 1]

  , testCase "leaves a string tag unresolved when DT_STRTAB lies in no PT_LOAD" $
      resolveDynamicValues [stringTableLoad] [(dtStrtab, 0x9000), (dtRpath, 1)]
        @?= [DynNumber 0x9000, DynUnresolved 1]

  , testCase "only maps addresses through PT_LOAD segments" $
      resolveDynamicValues [stringTableLoad { phType = PT_NOTE }] [(dtStrtab, stringTableVAddr), (dtRpath, 1)]
        @?= [DynNumber stringTableVAddr, DynUnresolved 1]

  , testCase "leaves a string tag unresolved when its offset lies past the segment's file bytes" $
      resolveDynamicValues [stringTableLoad] [(dtStrtab, stringTableVAddr), (dtRpath, 0x500)]
        @?= [DynNumber stringTableVAddr, DynUnresolved 0x500]

  , testCase "does not read a string table from the memory-only tail of a PT_LOAD" $
      resolveDynamicValues [stringTableLoad { phMemSz = 0x1000 }] [(dtStrtab, stringTableVAddr + 0x800), (dtRpath, 1)]
        @?= [DynNumber (stringTableVAddr + 0x800), DynUnresolved 1]

  , testCase "does not wrap a string offset that overflows 32 bits" $
      resolveDynamicValues [stringTableLoad] [(dtStrtab, stringTableVAddr), (dtRpath, 0x100000001)]
        @?= [DynNumber stringTableVAddr, DynUnresolved 0x100000001]

  , testCase "leaves a string tag unresolved when its bytes are not valid UTF-8" $
      resolveDynamicValues [stringTableLoad] [(dtStrtab, stringTableVAddr), (dtRpath, invalidUtf8Offset)]
        @?= [DynNumber stringTableVAddr, DynUnresolved invalidUtf8Offset]
  ]

dynamicValue :: DynamicTag -> ElfFile -> Maybe DynamicValue
dynamicValue tag = fmap dynVal . find ((== tag) . dynTag) . dynEntries

sectionField :: (SectionHeader -> Word64) -> SectionName -> ElfFile -> Maybe DynamicValue
sectionField field name = fmap (DynNumber . field) . sectionNamed name

isOtherTag :: DynamicTag -> Bool
isOtherTag (DT_OTHER _) = True
isOtherTag _ = False

resolveDynamicValues :: [ProgramHeader] -> [(Word64, Word64)] -> [DynamicValue]
resolveDynamicValues loads entries = map dynVal (parseDynamicEntries (loads <> [dynamicSegment entries]))

dynamicSegment :: [(Word64, Word64)] -> ProgramHeader
dynamicSegment entries = defaultProgramHeader
  { phType = PT_DYNAMIC, phFileSz = fromIntegral (BS.length contents), phContents = contents }
  where
    contents = BSL.toStrict (runPut (traverse_ putDynamicEntry (entries <> [(0, 0)])))
    putDynamicEntry (tag, value) = putWord64le tag *> putWord64le value

loadSegmentAt :: Addr -> BS.ByteString -> ProgramHeader
loadSegmentAt vaddr contents = defaultProgramHeader
  { phType = PT_LOAD, phVAddr = vaddr, phFileSz = size, phMemSz = size, phContents = contents }
  where
    size = fromIntegral (BS.length contents)

stringTableLoad :: ProgramHeader
stringTableLoad = loadSegmentAt 0x2000 (BS.replicate 0x40 0x58 <> dynamicStringTable)

decoyLoad :: ProgramHeader
decoyLoad = loadSegmentAt 0 (BS.replicate 0x100 0x58)

stringTableVAddr :: Addr
stringTableVAddr = 0x2040

dynamicStringTable :: BS.ByteString
dynamicStringTable = "\0./lib\0libc.so.6\0" <> BS.pack [0xff, 0xfe, 0]

invalidUtf8Offset :: Word64
invalidUtf8Offset = 17

dtNeeded, dtStrtab, dtRpath, dtInitArraySz, dtRunpath :: Word64
dtNeeded      = 1
dtStrtab      = 5
dtRpath       = 15
dtInitArraySz = 27
dtRunpath     = 29
