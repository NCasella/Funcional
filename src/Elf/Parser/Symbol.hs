module Elf.Parser.Symbol (parseSymbols) where

import Control.Monad (replicateM, zipWithM)
import Data.Binary.Get (Get, getWord16le, getWord32le, getWord64le, getWord8, runGet)
import Data.Bits (shiftR, (.&.))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.Word (Word16, Word32, Word64, Word8)

import Elf.Parser.Internal (ParserErr (..), readCString)
import Elf.Types

symEntrySize :: Int
symEntrySize = 24

data RawSymbol = RawSymbol{
  rawStName  :: Word32,
  rawStInfo  :: Word8,
  rawStShndx :: Word16,
  rawStValue :: Addr,
  rawStSize  :: Word64
  }

getRawSymbol :: Get RawSymbol
getRawSymbol = RawSymbol <$> getWord32le <*> getWord8 <* getWord8
  <*> getWord16le <*> getWord64le <*> getWord64le

toSymbolBinding :: Word8 -> SymbolBinding
toSymbolBinding 0 = STB_LOCAL
toSymbolBinding 1 = STB_GLOBAL
toSymbolBinding 2 = STB_WEAK
toSymbolBinding n = STB_OTHER n

toSymbolType :: Word8 -> SymbolType
toSymbolType 0 = STT_NOTYPE
toSymbolType 1 = STT_OBJECT
toSymbolType 2 = STT_FUNC
toSymbolType 3 = STT_SECTION
toSymbolType 4 = STT_FILE
toSymbolType n = STT_OTHER n

toSectionIndex :: Word16 -> SectionIndex
toSectionIndex 0 = SHN_UNDEF
toSectionIndex 0xfff1 = SHN_ABS
toSectionIndex 0xfff2 = SHN_COMMON
toSectionIndex n
  | n < 0xff00 = SHN_INDEX n
  | otherwise = SHN_OTHER n

isSymbolTable :: SectionHeader -> Bool
isSymbolTable sh = shType sh `elem` [SHT_SYMTAB, SHT_DYNSYM]

linkedStringTable :: [SectionHeader] -> Int -> SectionHeader -> Either ParserErr BS.ByteString
linkedStringTable sections idx symtab = case drop (fromIntegral (shLink symtab)) sections of
  (strtab : _) | shType strtab == SHT_STRTAB -> Right (shContents strtab)
  _ -> Left (SymbolTableLinkInvalid idx)

toSymbol :: Bool -> BS.ByteString -> Int -> Int -> RawSymbol -> Either ParserErr Symbol
toSymbol isDynamic strtab tableIdx symIdx raw = case readCString strtab (rawStName raw) of
  Nothing -> Left (MalformedSymbolName tableIdx symIdx)
  Just name -> Right Symbol{
    symName      = name,
    symValue     = rawStValue raw,
    symSize      = rawStSize raw,
    symBind      = toSymbolBinding (rawStInfo raw `shiftR` 4),
    symType      = toSymbolType (rawStInfo raw .&. 0xf),
    symShndx     = toSectionIndex (rawStShndx raw),
    symIsDynamic = isDynamic
    }

parseSymbolTable :: [SectionHeader] -> (Int, SectionHeader) -> Either ParserErr [Symbol]
parseSymbolTable sections (idx, symtab) =
  linkedStringTable sections idx symtab >>= \strtab ->
    zipWithM (toSymbol isDynamic strtab idx) [0 ..] rawSymbols
  where
    isDynamic  = shType symtab == SHT_DYNSYM
    contents   = shContents symtab
    rawSymbols = runGet (replicateM (BS.length contents `div` symEntrySize) getRawSymbol) (BSL.fromStrict contents)

parseSymbols :: [SectionHeader] -> Either ParserErr [Symbol]
parseSymbols sections = concat <$> traverse (parseSymbolTable sections) symbolTables
  where
    symbolTables = filter (isSymbolTable . snd) (zip [0 ..] sections)
