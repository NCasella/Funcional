{-# LANGUAGE OverloadedStrings #-}

module Elf.Parser.SectionHeaderSpec (tests) where

import Data.Binary.Put (putWord32le, putWord64le, runPut)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.Maybe (listToMaybe)
import Data.Word (Word32, Word64)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import Elf.Parser (ParserErr (..), parseHeader, parseSectionHeaders)
import Elf.Parser.SpecSupport (RefHeaderFields (..), defaultHeader, fixtureBinary, readelfHeaderFields, sectionNamed,
  segmentsOfType)
import Elf.Types
import Fixtures (withFixtureElf)

tests :: TestTree
tests = testGroup "parseSectionHeaders"
  [ testCase "reads every section header of the baseline fixture" $
      withFixtureElf "baseline" $ \elf -> do
        ref <- readelfHeaderFields fixtureBinary
        let shs = sectHeaders elf
        length shs @?= fromIntegral (refShNum ref)

        map (\sh -> (shName sh, shType sh)) (take 1 shs) @?= [("", SHT_NULL)]
        map (\sh -> (shName sh, shType sh)) (take 1 (drop (fromIntegral (refShStrNdx ref)) shs))
          @?= [(".shstrtab", SHT_STRTAB)]

        sectionShape ".interp" elf @?= Just (SHT_PROGBITS, sectionFlags False True False)
        sectionShape ".init" elf @?= Just (SHT_PROGBITS, sectionFlags False True True)
        sectionShape ".init_array" elf @?= Just (SHT_INIT_ARRAY, sectionFlags True True False)
        sectionShape ".bss" elf @?= Just (SHT_NOBITS, sectionFlags True True False)
        fmap fst (sectionShape ".gnu.version" elf) @?= Just (SHT_OTHER 0x6fffffff)

  , testCase "reads .interp from the same bytes as PT_INTERP" $
      withFixtureElf "baseline" $ \elf ->
        fmap (\sh -> (shOffset sh, shContents sh)) (sectionNamed ".interp" elf)
          @?= fmap (\ph -> (phOffset ph, phContents ph)) (listToMaybe (segmentsOfType PT_INTERP elf))

  , testCase "slices each section's contents to its size, and none for SHT_NOBITS" $
      withFixtureElf "baseline" $ \elf -> do
        filter (\sh -> shType sh /= SHT_NOBITS && fromIntegral (BS.length (shContents sh)) /= shSize sh) (sectHeaders elf)
          @?= []
        fmap shContents (sectionNamed ".bss" elf) @?= Just BS.empty

  , testCase "treats e_shnum == 0 with e_shoff == 0 as no section headers" $
      parseSectionHeaders (defaultHeader { ehShOff = 0, ehShNum = 0 }) BS.empty @?= Right []

  , testCase "rejects extended section numbering (e_shnum == 0, e_shoff /= 0)" $
      parseSectionHeaders (defaultHeader { ehShOff = 100, ehShNum = 0 }) BS.empty @?= Left ExtendedSectionNumberingUnsupported

  , testCase "rejects a section header table beyond the file" $
      parseSectionHeaders (defaultHeader { ehShOff = 1000000, ehShNum = 1 }) BS.empty @?= Left SectionHeaderTableOutOfBounds

  , testCase "rejects a shstrndx pointing past the section header table" $
      parseSectionHeaders (defaultHeader { ehShOff = 0, ehShNum = 1, ehShStrNdx = 5 }) (BS.replicate 64 0)
        @?= Left StringTableIndexOutOfBounds

  , testCase "rejects extended section numbering (e_shstrndx == SHN_XINDEX)" $
      parseSectionHeaders (defaultHeader { ehShOff = 0, ehShNum = 1, ehShStrNdx = 0xffff }) (BS.replicate 64 0)
        @?= Left ExtendedSectionNumberingUnsupported

  , testCase "reads sections as unnamed when e_shstrndx is SHN_UNDEF" $ do
      bytes <- BS.readFile fixtureBinary
      case parseHeader bytes of
        Left err -> assertFailure ("expected Right, got Left " <> show err)
        Right hdr -> case parseSectionHeaders (hdr { ehShStrNdx = 0 }) bytes of
          Left err -> assertFailure ("expected Right, got Left " <> show err)
          Right shs -> do
            length shs @?= fromIntegral (ehShNum hdr)
            map shName shs @?= replicate (length shs) ""

  , testCase "rejects a section whose offset+size exceeds the file" $
      parseSectionHeaders (defaultHeader { ehShOff = 0, ehShNum = 2, ehShStrNdx = 1 }) outOfBoundsSectionTable
        @?= Left (SectionOutOfBounds 0)
  ]

sectionShape :: SectionName -> ElfFile -> Maybe (SectionType, SectionFlags)
sectionShape name = fmap (\sh -> (shType sh, shFlags sh)) . sectionNamed name

sectionFlags :: Bool -> Bool -> Bool -> SectionFlags
sectionFlags write alloc exec = SectionFlags { shfWrite = write, shfAlloc = alloc, shfExecInstr = exec }

sectionHeaderEntry :: Word32 -> Word64 -> Word64 -> Word64 -> BS.ByteString
sectionHeaderEntry shType_ shOffset_ shSize_ shFlags_ = BSL.toStrict $ runPut $ do
  putWord32le 0        -- sh_name
  putWord32le shType_
  putWord64le shFlags_
  putWord64le 0        -- sh_addr
  putWord64le shOffset_
  putWord64le shSize_
  putWord32le 0        -- sh_link
  putWord32le 0        -- sh_info
  putWord64le 0        -- sh_addralign
  putWord64le 0        -- sh_entsize

outOfBoundsSectionTable :: BS.ByteString
outOfBoundsSectionTable =
  sectionHeaderEntry 1 1000 10 0 <> sectionHeaderEntry 3 128 1 0 <> BS.singleton 0
