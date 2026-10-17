module Elf.Parser.Internal ( ParserErr (..) , withinBounds , sliceAt , readCString
  , headerSize , phEntrySize , shEntrySize , shnUndef , shnXindex ) where

import qualified Data.ByteString as BS
import Data.Text (Text)
import Data.Text.Encoding (decodeUtf8')
import Data.Word (Word16, Word32, Word64, Word8)

import Elf.Types (Offset)

data ParserErr = TooShort Int | BadMagic | UnsupportedClass Word8 | UnsupportedData Word8
  | ProgramHeaderTableOutOfBounds | SegmentOutOfBounds Int | ExtendedSectionNumberingUnsupported
  | SectionHeaderTableOutOfBounds| StringTableIndexOutOfBounds | SectionOutOfBounds Int
  | MalformedSectionName Int | SymbolTableLinkInvalid Int | MalformedSymbolName Int Int
  deriving (Eq, Show)

shnUndef :: Word16
shnUndef = 0

shnXindex :: Word16
shnXindex = 0xffff

headerSize :: Int
headerSize = 64

phEntrySize :: Int
phEntrySize = 56

shEntrySize :: Int
shEntrySize = 64

withinBounds :: Int -> Word64 -> Word64 -> Bool
withinBounds fileLen offset len = toInteger offset + toInteger len <= toInteger fileLen

sliceAt :: BS.ByteString -> Offset -> Word64 -> BS.ByteString
sliceAt bytes offset len = BS.take (fromIntegral len) (BS.drop (fromIntegral offset) bytes)

readCString :: BS.ByteString -> Word32 -> Maybe Text
readCString bytes offset
  | fromIntegral offset >= BS.length bytes = Nothing
  | otherwise = either (const Nothing) Just (decodeUtf8' (BS.takeWhile (/= 0) (BS.drop (fromIntegral offset) bytes)))
