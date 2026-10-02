module Elf.Parser.Dynamic (parseDynamicEntries) where

import Control.Monad (replicateM)
import Data.Binary.Get (Get, getWord64le, runGet)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BSL
import Data.List (find)
import Data.Word (Word64)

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

toDynamicEntry :: RawDynamicEntry -> DynamicEntry
toDynamicEntry raw = DynamicEntry{ 
  dynTag = toDynamicTag (rawDynTag raw), 
  dynVal = rawDynVal raw
  }

parseDynamicEntries :: [ProgramHeader] -> [DynamicEntry]
parseDynamicEntries phs = case find ((== PT_DYNAMIC) . phType) phs of
  Nothing -> []
  Just segment -> map toDynamicEntry (takeWhile ((/= 0) . rawDynTag) rawEntries)
    where
      contents   = phContents segment
      entryCount = BS.length contents `div` dynEntrySize
      rawEntries = runGet (replicateM entryCount getRawDynamicEntry) (BSL.fromStrict contents)
