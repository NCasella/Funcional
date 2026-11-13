
module Elf.Types( Addr, Offset, SectionName, Locus (..), ElfType (..), MachineType (..), OSAbiIdentifier (..), ElfHeader (..)
  ,SegmentType (..), SegmentFlags (..)
  ,ProgramHeader (..),SectionType (..), 
  SectionFlags (..), SectionHeader (..), DynamicTag (..), DynamicEntry (..)
  ,SymbolBinding (..), SymbolType (..), SectionIndex (..), DynamicValue(..),
  Symbol (..), OverlayInfo (..), ElfFile (..)) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Word (Word8, Word16, Word32, Word64)

type Addr = Word64
type Offset = Word64
type SectionName = Text


data Locus= AtSegment Int | AtSection Int | AtDynEntry Int  
  | AtHeader | AtOverlay deriving (Eq, Ord, Show)

data ElfType = ET_NONE | ET_REL | ET_EXEC | ET_DYN | ET_CORE | ET_OTHER Word16 deriving (Eq, Show)

data MachineType = EM_X86_64 | EM_AARCH64 | EM_RISCV | EM_OTHER Word16 deriving (Eq, Show)

data OSAbiIdentifier = ELFOSABI_SYSV | ELFOSABI_GNU | ELFOSABI_OTHER Word8 deriving (Eq, Show)

data ElfHeader = ElfHeader{ 
  ehType  :: ElfType,
  ehMachine :: MachineType,
  ehVersion :: Word32,
  ehEntry :: Addr,
  ehPhOff :: Offset,
  ehShOff :: Offset,
  ehFlags :: Word32,
  ehPhNum :: Word16,
  ehShNum :: Word16,
  ehShStrNdx :: Word16,
  ehOsAbi  :: OSAbiIdentifier
  }deriving (Eq, Show)

data SegmentType = PT_NULL | PT_LOAD | PT_DYNAMIC | PT_INTERP | PT_NOTE 
  | PT_PHDR | PT_TLS | PT_GNU_EH_FRAME | PT_GNU_STACK | 
  PT_GNU_RELRO | PT_OTHER Word32 deriving (Eq, Ord, Show)

data SegmentFlags = SegmentFlags { 
  segReadable   :: Bool, 
  segWritable   :: Bool, 
  segExecutable :: Bool
  } deriving (Eq, Ord, Show)

data ProgramHeader = ProgramHeader { 
  phType     :: SegmentType, 
  phFlags    :: SegmentFlags, 
  phOffset   :: Offset, 
  phVAddr    :: Addr, 
  phPAddr    :: Addr, 
  phFileSz   :: Word64, 
  phMemSz    :: Word64, 
  phAlign    :: Word64, 
  phContents :: ByteString
  } deriving (Eq, Show)

data SectionType = SHT_NULL| SHT_PROGBITS| SHT_SYMTAB| SHT_STRTAB| SHT_RELA| SHT_HASH| SHT_DYNAMIC|
 SHT_NOTE | SHT_NOBITS | SHT_REL | SHT_DYNSYM | SHT_INIT_ARRAY 
 | SHT_FINI_ARRAY | SHT_GNU_HASH | SHT_OTHER Word32 deriving (Eq, Ord, Show)

data SectionFlags = SectionFlags{
  shfWrite:: Bool,
  shfAlloc:: Bool, 
  shfExecInstr:: Bool
  } deriving (Eq, Ord, Show)

data SectionHeader = SectionHeader{ 
  shName   :: SectionName, 
  shType     :: SectionType, 
  shFlags    :: SectionFlags, 
  shAddr     :: Addr, 
  shOffset   :: Offset, 
  shSize     :: Word64, 
  shLink     :: Word32, 
  shInfo     :: Word32, 
  shAddralign:: Word64, 
  shEntsize  :: Word64, 
  shContents :: ByteString  
  } deriving (Eq, Show)

data DynamicTag = DT_NULL | DT_NEEDED | DT_RPATH | DT_RUNPATH | DT_TEXTREL 
  | DT_FLAGS | DT_INIT_ARRAY | DT_FINI_ARRAY | DT_INIT_ARRAYSZ 
  | DT_FINI_ARRAYSZ | DT_SYMTAB | DT_STRTAB 
  | DT_HASH | DT_GNU_HASH | DT_OTHER Word64 deriving (Eq, Ord, Show)

data DynamicEntry = DynamicEntry{ 
  dynTag :: DynamicTag, 
  dynVal :: DynamicValue
  } deriving (Eq, Show)

data DynamicValue = DynNumber Word64 | DynString Text | DynUnresolved Word64 deriving (Eq,Show)

data SymbolBinding = STB_LOCAL | STB_GLOBAL | STB_WEAK | STB_OTHER Word8 deriving (Eq, Show)

data SymbolType = STT_NOTYPE | STT_OBJECT | STT_FUNC | STT_SECTION | STT_FILE | STT_OTHER Word8 deriving (Eq, Show)

data SectionIndex = SHN_UNDEF | SHN_ABS | SHN_COMMON | SHN_INDEX Word16 | SHN_OTHER Word16 deriving (Eq, Show)

data Symbol = Symbol{ 
  symName :: Text,
  symValue:: Addr,
  symSize :: Word64,
  symBind :: SymbolBinding,
  symType :: SymbolType,
  symShndx:: SectionIndex,
  symIsDynamic :: Bool     
  } deriving (Eq, Show)

data OverlayInfo = OverlayInfo{
  overlayOffset   :: Offset, 
  overlaySize     :: Word64, 
  overlayContents :: ByteString
  } deriving (Eq, Ord, Show)

data ElfFile = ElfFile{
  elfHeader   :: ElfHeader,
  progHeaders :: [ProgramHeader],
  sectHeaders :: [SectionHeader],
  dynEntries :: [DynamicEntry],
  symbols :: [Symbol],
  overlay :: Maybe OverlayInfo
  } deriving (Eq, Show)
