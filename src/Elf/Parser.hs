module Elf.Parser( ParserErr (..), parseHeader, parseProgramHeaders, parseSectionHeaders) where

import Control.Monad (replicateM, zipWithM)
import Data.Binary.Get (Get, getByteString, getWord16le, getWord32le, getWord64le, getWord8, runGet, skip)
import Data.Bits (testBit)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.Text.Encoding (decodeUtf8')
import Data.Word (Word16, Word32, Word64, Word8)

import Elf.Types

data ParserErr = TooShort Int | BadMagic | UnsupportedClass Word8 | UnsupportedData Word8 
  | ProgramHeaderTableOutOfBounds | SegmentOutOfBounds Int | ExtendedSectionNumberingUnsupported
  | SectionHeaderTableOutOfBounds | StringTableIndexOutOfBounds
  | SectionOutOfBounds Int | MalformedSectionName Int deriving (Eq, Show)

headerSize :: Int
headerSize = 64

elfMagic :: BS.ByteString
elfMagic = BS.pack [0x7f, 0x45, 0x4c, 0x46]

data RawHeader = RawHeader { 
  rawMagic    :: BS.ByteString,
  rawClass    :: Word8,
  rawData     :: Word8,
  rawOsAbi    :: Word8,
  rawType     :: Word16,
  rawMachine  :: Word16,
  rawVersion  :: Word32,
  rawEntry    :: Addr,
  rawPhOff    :: Offset,
  rawShOff    :: Offset,
  rawFlags    :: Word32,
  rawPhNum    :: Word16,
  rawShNum    :: Word16,
  rawShStrNdx :: Word16
  }

getRawHeader :: Get RawHeader
getRawHeader =
  RawHeader
    <$> getByteString 4   -- magic
    <*> getWord8          -- class
    <*> getWord8          -- data
    <*  getWord8          -- ei_version 
    <*> getWord8          -- osabi
    <*  getWord8          -- ei_abiversion 
    <*  skip 7            -- ei_pad
    <*> getWord16le       -- e_type
    <*> getWord16le       -- e_machine
    <*> getWord32le       -- e_version
    <*> getWord64le       -- e_entry
    <*> getWord64le       -- e_phoff
    <*> getWord64le       -- e_shoff
    <*> getWord32le       -- e_flags
    <*  getWord16le       -- e_ehsize 
    <*  getWord16le       -- e_phentsize 
    <*> getWord16le       -- e_phnum
    <*  getWord16le       -- e_shentsize 
    <*> getWord16le       -- e_shnum
    <*> getWord16le       -- e_shstrndx

toElfType :: Word16 -> ElfType
toElfType 0 = ET_NONE
toElfType 1 = ET_REL
toElfType 2 = ET_EXEC
toElfType 3 = ET_DYN
toElfType 4 = ET_CORE
toElfType n = ET_OTHER n

toElfHeader :: RawHeader -> Either ParserErr ElfHeader
toElfHeader raw
  | rawMagic raw /= elfMagic = Left BadMagic
  | rawClass raw /= 2 = Left (UnsupportedClass (rawClass raw))
  | rawData raw /= 1 = Left (UnsupportedData (rawData raw))
  | otherwise = Right ElfHeader { 
      ehType = toElfType (rawType raw), 
      ehMachine = rawMachine raw, 
      ehVersion = rawVersion raw, 
      ehEntry = rawEntry raw, 
      ehPhOff = rawPhOff raw, 
      ehShOff = rawShOff raw, 
      ehFlags = rawFlags raw, 
      ehPhNum = rawPhNum raw, 
      ehShNum = rawShNum raw, 
      ehShStrNdx = rawShStrNdx raw, 
      ehOsAbi = rawOsAbi raw
      }

parseHeader :: BS.ByteString -> Either ParserErr ElfHeader
parseHeader bs
  | BS.length bs < headerSize = Left (TooShort (BS.length bs))
  | otherwise = toElfHeader (runGet getRawHeader (BSL.fromStrict (BS.take headerSize bs)))

withinBounds :: Int -> Word64 -> Word64 -> Bool
withinBounds fileLen offset len = toInteger offset + toInteger len <= toInteger fileLen

sliceAt :: BS.ByteString -> Offset -> Word64 -> BS.ByteString
sliceAt bytes offset len = BS.take (fromIntegral len) (BS.drop (fromIntegral offset) bytes)

phEntrySize :: Int
phEntrySize = 56

data RawProgramHeader = RawProgramHeader { 
  rawPhType   :: Word32, 
  rawPhFlags  :: Word32, 
  rawPhOffset :: Offset, 
  rawPhVAddr  :: Addr, 
  rawPhPAddr  :: Addr, 
  rawPhFileSz :: Word64, 
  rawPhMemSz  :: Word64, 
  rawPhAlign  :: Word64
  }

getRawProgramHeader :: Get RawProgramHeader
getRawProgramHeader =
  RawProgramHeader <$> getWord32le <*> getWord32le <*> getWord64le <*> getWord64le
    <*> getWord64le <*> getWord64le <*> getWord64le <*> getWord64le

toSegmentType :: Word32 -> SegmentType
toSegmentType 0 = PT_NULL
toSegmentType 1 = PT_LOAD
toSegmentType 2 = PT_DYNAMIC
toSegmentType 3 = PT_INTERP
toSegmentType 4 = PT_NOTE
toSegmentType 6 = PT_PHDR
toSegmentType 7 = PT_TLS
toSegmentType 0x6474e550 = PT_GNU_EH_FRAME
toSegmentType 0x6474e551 = PT_GNU_STACK
toSegmentType 0x6474e552 = PT_GNU_RELRO
toSegmentType n = PT_OTHER n

toSegmentFlags :: Word32 -> SegmentFlags
toSegmentFlags flags = SegmentFlags{ 
  segReadable   = testBit flags 2, 
  segWritable   = testBit flags 1, 
  segExecutable = testBit flags 0
  }

toProgramHeader :: BS.ByteString -> Int -> RawProgramHeader -> Either ParserErr ProgramHeader
toProgramHeader fileBytes idx raw
  | not (withinBounds (BS.length fileBytes) (rawPhOffset raw) (rawPhFileSz raw)) = Left (SegmentOutOfBounds idx)
  | otherwise = Right ProgramHeader{ 
      phType     = toSegmentType (rawPhType raw), 
      phFlags    = toSegmentFlags (rawPhFlags raw), 
      phOffset   = rawPhOffset raw, 
      phVAddr    = rawPhVAddr raw, 
      phPAddr    = rawPhPAddr raw, 
      phFileSz   = rawPhFileSz raw, 
      phMemSz    = rawPhMemSz raw, 
      phAlign    = rawPhAlign raw, 
      phContents = sliceAt fileBytes (rawPhOffset raw) (rawPhFileSz raw)
      }

parseProgramHeaders :: ElfHeader -> BS.ByteString -> Either ParserErr [ProgramHeader]
parseProgramHeaders hdr fileBytes
  | not (withinBounds (BS.length fileBytes) (ehPhOff hdr) tableSize) = Left ProgramHeaderTableOutOfBounds
  | otherwise = zipWithM (toProgramHeader fileBytes) [0 ..] rawHeaders
  where
    phCount    = fromIntegral (ehPhNum hdr)
    tableSize  = fromIntegral (ehPhNum hdr) * fromIntegral phEntrySize
    tableBytes = sliceAt fileBytes (ehPhOff hdr) tableSize
    rawHeaders = runGet (replicateM phCount getRawProgramHeader) (BSL.fromStrict tableBytes)

shEntrySize :: Int
shEntrySize = 64

data RawSectionHeader = RawSectionHeader{ 
  rawShName :: Word32, 
  rawShType :: Word32, 
  rawShFlags :: Word64, 
  rawShAddr :: Addr, 
  rawShOffset:: Offset, 
  rawShSize :: Word64, 
  rawShLink :: Word32, 
  rawShInfo :: Word32, 
  rawShAddralign :: Word64, 
  rawShEntsize :: Word64
  }

getRawSectionHeader :: Get RawSectionHeader
getRawSectionHeader =
  RawSectionHeader <$> getWord32le <*> getWord32le <*> getWord64le <*> getWord64le 
  <*> getWord64le <*> getWord64le <*> getWord32le <*> getWord32le <*> getWord64le <*> getWord64le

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

resolveSectionName :: Int -> BS.ByteString -> Word32 -> Either ParserErr SectionName
resolveSectionName idx strtabBytes offset
  | fromIntegral offset >= BS.length strtabBytes = Left (MalformedSectionName idx)
  | otherwise = case decodeUtf8' nameBytes of
      Left _ -> Left (MalformedSectionName idx)
      Right name -> Right name
  where
    nameBytes = BS.takeWhile (/= 0) (BS.drop (fromIntegral offset) strtabBytes)

toSectionHeader :: BS.ByteString -> BS.ByteString -> Int -> RawSectionHeader -> Either ParserErr SectionHeader
toSectionHeader fileBytes strtabBytes idx raw =
  mkSectionHeader <$> resolveSectionName idx strtabBytes (rawShName raw) <*> sectionContents
  where
    sectionType = toSectionType (rawShType raw)
    sectionContents
      | sectionType == SHT_NOBITS = Right BS.empty
      | not (withinBounds (BS.length fileBytes) (rawShOffset raw) (rawShSize raw)) = Left (SectionOutOfBounds idx)
      | otherwise = Right (sliceAt fileBytes (rawShOffset raw) (rawShSize raw))
    mkSectionHeader name contents = SectionHeader
      { shName      = name, 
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
  | not (withinBounds (BS.length fileBytes) (ehShOff hdr) tableSize) = Left SectionHeaderTableOutOfBounds
  | fromIntegral (ehShStrNdx hdr) >= length rawHeaders = Left StringTableIndexOutOfBounds
  | otherwise = strtabBytes >>= \strtab -> zipWithM (toSectionHeader fileBytes strtab) [0 ..] rawHeaders
  where
    shCount = fromIntegral (ehShNum hdr)
    tableSize = fromIntegral (ehShNum hdr) * fromIntegral shEntrySize
    tableBytes = sliceAt fileBytes (ehShOff hdr) tableSize
    rawHeaders = runGet (replicateM shCount getRawSectionHeader) (BSL.fromStrict tableBytes)
    strtabHeader = rawHeaders !! fromIntegral (ehShStrNdx hdr)
    strtabBytes | not (withinBounds (BS.length fileBytes) (rawShOffset strtabHeader) (rawShSize strtabHeader)) =
          Left (SectionOutOfBounds (fromIntegral (ehShStrNdx hdr)))
      | otherwise = Right (sliceAt fileBytes (rawShOffset strtabHeader) (rawShSize strtabHeader))


