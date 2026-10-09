{-# LANGUAGE OverloadedStrings #-}

module Elf.Parser.SectionHeader (parseSectionHeaders) where

import Control.Monad (replicateM, zipWithM)
import Data.Binary.Get (Get, getWord32le, getWord64le, runGet)
import Data.Bits (testBit)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.Word (Word16, Word32, Word64)

import Elf.Parser.Internal (ParserErr (..), readCString, shEntrySize, sliceAt, withinBounds)
import Elf.Types

data RawSectionHeader = RawSectionHeader{ 
  rawShName      :: Word32,
  rawShType      :: Word32,
  rawShFlags     :: Word64,
  rawShAddr      :: Addr,
  rawShOffset    :: Offset,
  rawShSize      :: Word64,
  rawShLink      :: Word32,
  rawShInfo      :: Word32,
  rawShAddralign :: Word64,
  rawShEntsize   :: Word64
  }

getRawSectionHeader :: Get RawSectionHeader
getRawSectionHeader = RawSectionHeader <$> getWord32le <*> getWord32le <*> getWord64le 
  <*> getWord64le <*> getWord64le <*> getWord64le <*> getWord32le <*> getWord32le 
  <*> getWord64le <*> getWord64le

toSectionType :: Word32 -> SectionType
toSectionType 0 = SHT_NULL
toSectionType 1 = SHT_PROGBITS
toSectionType 2 = SHT_SYMTAB
toSectionType 3 = SHT_STRTAB
toSectionType 4 = SHT_RELA
toSectionType 5 = SHT_HASH
toSectionType 6 = SHT_DYNAMIC
toSectionType 7 = SHT_NOTE
toSectionType 8 = SHT_NOBITS
toSectionType 9 = SHT_REL
toSectionType 11 = SHT_DYNSYM
toSectionType 14 = SHT_INIT_ARRAY
toSectionType 15 = SHT_FINI_ARRAY
toSectionType 0x6ffffff6 = SHT_GNU_HASH
toSectionType n = SHT_OTHER n

toSectionFlags :: Word64 -> SectionFlags
toSectionFlags flags = SectionFlags{ 
  shfWrite     = testBit flags 0,
  shfAlloc     = testBit flags 1,
  shfExecInstr = testBit flags 2
  }

shnUndef :: Word16
shnUndef = 0

shnXindex :: Word16
shnXindex = 0xffff

resolveSectionName :: Int -> Maybe BS.ByteString -> Word32 -> Either ParserErr SectionName
resolveSectionName idx (Just nameBytes) offset =
  maybe (Left (MalformedSectionName idx)) Right (readCString nameBytes offset)
resolveSectionName _ Nothing _ = Right ""

toSectionHeader :: BS.ByteString -> Maybe BS.ByteString -> Int -> RawSectionHeader -> Either ParserErr SectionHeader
toSectionHeader fileBytes nameTable idx raw =
  mkSectionHeader <$> resolveSectionName idx nameTable (rawShName raw) <*> sectionContents
  where
    sectionType = toSectionType (rawShType raw)
    sectionContents
      | sectionType == SHT_NOBITS = Right BS.empty
      | not (withinBounds (BS.length fileBytes) (rawShOffset raw) (rawShSize raw)) = Left (SectionOutOfBounds idx)
      | otherwise = Right (sliceAt fileBytes (rawShOffset raw) (rawShSize raw))
    mkSectionHeader name contents = SectionHeader{ 
      shName      = name,
      shType      = sectionType,
      shFlags     = toSectionFlags (rawShFlags raw),
      shAddr      = rawShAddr raw,
      shOffset    = rawShOffset raw,
      shSize      = rawShSize raw,
      shLink      = rawShLink raw,
      shInfo      = rawShInfo raw,
      shAddralign = rawShAddralign raw,
      shEntsize   = rawShEntsize raw,
      shContents  = contents
      }

parseSectionHeaders :: ElfHeader -> BS.ByteString -> Either ParserErr [SectionHeader]
parseSectionHeaders hdr fileBytes
  | ehShNum hdr == 0 && ehShOff hdr == 0 = Right []
  | ehShNum hdr == 0 = Left ExtendedSectionNumberingUnsupported
  | ehShStrNdx hdr == shnXindex = Left ExtendedSectionNumberingUnsupported
  | not (withinBounds (BS.length fileBytes) (ehShOff hdr) tableSize) = Left SectionHeaderTableOutOfBounds
  | fromIntegral (ehShStrNdx hdr) >= length rawHeaders = Left StringTableIndexOutOfBounds
  | otherwise = nameTable >>= \names -> zipWithM (toSectionHeader fileBytes names) [0 ..] rawHeaders
  where
    shCount      = fromIntegral (ehShNum hdr)
    tableSize    = fromIntegral (ehShNum hdr) * fromIntegral shEntrySize
    tableBytes   = sliceAt fileBytes (ehShOff hdr) tableSize
    rawHeaders   = runGet (replicateM shCount getRawSectionHeader) (BSL.fromStrict tableBytes)
    strtabHeader = rawHeaders !! fromIntegral (ehShStrNdx hdr)
    nameTable
      | ehShStrNdx hdr == shnUndef = Right Nothing
      | not (withinBounds (BS.length fileBytes) (rawShOffset strtabHeader) (rawShSize strtabHeader)) =
          Left (SectionOutOfBounds (fromIntegral (ehShStrNdx hdr)))
      | otherwise = Right (Just (sliceAt fileBytes (rawShOffset strtabHeader) (rawShSize strtabHeader)))
