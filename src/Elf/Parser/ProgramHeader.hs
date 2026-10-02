module Elf.Parser.ProgramHeader (parseProgramHeaders) where

import Control.Monad (replicateM, zipWithM)
import Data.Binary.Get (Get, getWord32le, getWord64le, runGet)
import Data.Bits (testBit)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.Word (Word32, Word64)

import Elf.Parser.Internal (ParserErr (..), sliceAt, withinBounds)
import Elf.Types
    ( Addr,
      ElfHeader(ehPhOff, ehPhNum),
      Offset,
      ProgramHeader(..),
      SegmentFlags(..),
      SegmentType(..) )

phEntrySize :: Int
phEntrySize = 56

data RawProgramHeader = RawProgramHeader
  { rawPhType   :: Word32, 
  rawPhFlags  :: Word32, 
  rawPhOffset :: Offset, 
  rawPhVAddr  :: Addr, 
  rawPhPAddr  :: Addr, 
  rawPhFileSz :: Word64, 
  rawPhMemSz  :: Word64, 
  rawPhAlign  :: Word64
  }

getRawProgramHeader :: Get RawProgramHeader
getRawProgramHeader = RawProgramHeader <$> getWord32le <*> getWord32le <*> getWord64le
  <*> getWord64le<*> getWord64le<*> getWord64le<*> getWord64le<*> getWord64le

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
toSegmentFlags flags = SegmentFlags { 
  segReadable = testBit flags 2, 
  segWritable = testBit flags 1, 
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
