module Elf.Parser.Dynamic (parseDynamicEntries) where

import Control.Monad (join, replicateM)
import Data.Binary.Get (Get, getWord64le, runGet)
import Data.Bits (toIntegralSized)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.List (find)
import Data.Word (Word64)

import Elf.Parser.Internal (readCString)
import Elf.Types

dynEntrySize :: Int
dynEntrySize = 16

data RawDynamicEntry = RawDynamicEntry{ 
  rawDynTag :: Word64, 
  rawDynVal :: Word64
  }

getRawDynamicEntry :: Get RawDynamicEntry
getRawDynamicEntry = RawDynamicEntry <$> getWord64le <*> getWord64le

toDynamicTag :: Word64 -> DynamicTag
toDynamicTag 0 = DT_NULL
toDynamicTag 1 = DT_NEEDED
toDynamicTag 4 = DT_HASH
toDynamicTag 5 = DT_STRTAB
toDynamicTag 6 = DT_SYMTAB
toDynamicTag 15 = DT_RPATH
toDynamicTag 22 = DT_TEXTREL
toDynamicTag 25 = DT_INIT_ARRAY
toDynamicTag 26 = DT_FINI_ARRAY
toDynamicTag 27 = DT_INIT_ARRAYSZ
toDynamicTag 28 = DT_FINI_ARRAYSZ
toDynamicTag 29 = DT_RUNPATH
toDynamicTag 30 = DT_FLAGS
toDynamicTag 0x6ffffef5 = DT_GNU_HASH
toDynamicTag n = DT_OTHER n

toDynamicEntry :: Maybe BS.ByteString -> RawDynamicEntry -> DynamicEntry
toDynamicEntry stringTable raw = DynamicEntry{
  dynTag = tag,
  dynVal = toDynamicValue stringTable tag (rawDynVal raw)
  }
  where
    tag = toDynamicTag (rawDynTag raw)

toDynamicValue ::Maybe BS.ByteString->DynamicTag ->Word64 -> DynamicValue
toDynamicValue stringTable tag raw
  | tag `elem`[DT_NEEDED, DT_RPATH, DT_RUNPATH] =readDynamicString stringTable raw
  | otherwise = DynNumber raw

readDynamicString:: Maybe BS.ByteString -> Word64 -> DynamicValue
readDynamicString stringTable raw =
  maybe (DynUnresolved raw) DynString (join (readCString <$> stringTable <*> toIntegralSized raw))

findStringTable :: [ProgramHeader] -> [RawDynamicEntry] -> Maybe BS.ByteString
findStringTable phs entries =
  rawDynVal <$> find ((== DT_STRTAB) . toDynamicTag . rawDynTag) entries >>= sliceAtVirtualAddress phs

sliceAtVirtualAddress :: [ProgramHeader] -> Addr -> Maybe BS.ByteString
sliceAtVirtualAddress programHeaders address = sliceFromAddress <$> find coversAddress programHeaders
  where
    coversAddress ph = phType ph == PT_LOAD && phVAddr ph <= address && address - phVAddr ph < phFileSz ph
    sliceFromAddress ph = BS.drop (fromIntegral (address - phVAddr ph)) (phContents ph)

parseDynamicEntries :: [ProgramHeader] -> [DynamicEntry]
parseDynamicEntries phs = case find ((== PT_DYNAMIC) . phType) phs of
  Nothing -> []
  Just segment -> map (toDynamicEntry (findStringTable phs entries)) entries
    where
      entries    = takeWhile ((/= 0) . rawDynTag) rawEntries
      contents   = phContents segment
      entryCount = BS.length contents `div` dynEntrySize
      rawEntries = runGet (replicateM entryCount getRawDynamicEntry) (BSL.fromStrict contents)
