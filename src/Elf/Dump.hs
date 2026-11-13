{-# LANGUAGE OverloadedStrings #-}
module Elf.Dump (Row (..), Table (..), dumpTables, renderTables) where

import qualified Data.ByteString as BS
import Data.List (find, transpose, (!?))
import Data.Maybe (maybeToList)
import Data.Text (Text)
import qualified Data.Text as T
import Numeric (showHex)

import Elf.Types

data Row = Row { rowLocus :: Maybe Locus, rowCells :: [Text] } deriving (Eq, Show)

data Table = Table { tableTitle :: Text, tableColumns :: [Text], tableRows :: [Row] } deriving (Eq, Show)

dumpTables :: ElfFile -> [Table]
dumpTables elf =
  [ headerTable (elfHeader elf) (progHeaders elf),
  Table { tableTitle = "Program Headers", tableColumns = ["#", "type", "offset", "vaddr", "filesz", "memsz", "align",
 "flags"], tableRows = (zipWith segmentRow [0 .. ] (progHeaders elf)) },
  Table { tableTitle = "Section Headers", tableColumns = ["#", "name", "type", "addr", "offset", "size", "flags"], tableRows = (zipWith sectionRow [0 .. ] (sectHeaders elf)) },
  Table { tableTitle = "Dynamic", tableColumns = ["#", "tag", "value"], tableRows = (zipWith dynamicRow [0 .. ] (dynEntries elf)) },
  symbolTable "Dynamic Symbols" (sectHeaders elf) (filter symIsDynamic (symbols elf)),
  symbolTable "Symbols" (sectHeaders elf) (filter (not . symIsDynamic) (symbols elf)),
  Table { tableTitle = "Overlay", tableColumns = ["offset", "size"], tableRows = (map overlayRow (maybeToList (overlay elf))) }
  ]

headerTable :: ElfHeader -> [ProgramHeader] -> Table
headerTable hdr phs = Table { tableTitle = "ELF Header", tableColumns = [], tableRows = [Row Nothing ["Type", tshow (ehType hdr)],
 Row { rowLocus = Nothing, rowCells = ["Machine", machineName (ehMachine hdr)] },
 Row { rowLocus = Nothing, rowCells = ["OS ABI", osAbiName (ehOsAbi hdr)] },
 Row { rowLocus = (Just AtHeader), rowCells = ["Entry point", hex (ehEntry hdr)] },
 Row { rowLocus = Nothing, rowCells = ["Interpreter", interpreterPath phs] },
 Row { rowLocus = Nothing, rowCells = ["Program headers", tableLocation (ehPhNum hdr) (ehPhOff hdr)] },
 Row { rowLocus = Nothing, rowCells = ["Section headers", tableLocation (ehShNum hdr) (ehShOff hdr)] }] }
  where tableLocation count offset = tshow count <> " at offset " <> hex offset

machineName :: MachineType -> Text
machineName EM_X86_64 = "x86-64"
machineName EM_AARCH64 = "AArch64"
machineName EM_RISCV = "RISC-V"
machineName (EM_OTHER other) = hex other

osAbiName :: OSAbiIdentifier -> Text
osAbiName ELFOSABI_SYSV = "System V"
osAbiName ELFOSABI_GNU = "GNU/Linux"
osAbiName (ELFOSABI_OTHER other) = hex other

interpreterPath :: [ProgramHeader] -> Text
interpreterPath phs = maybe "(none)" (printableText . BS.takeWhile (/= 0) . phContents) (find ((== PT_INTERP) . phType) phs)

printableText :: BS.ByteString -> Text
printableText = T.pack . map printableChar . BS.unpack
  where
    printableChar byte
      | byte >= 0x20 && byte <= 0x7e = toEnum (fromIntegral byte)
      | otherwise = '?'

segmentRow :: Int -> ProgramHeader -> Row
segmentRow index ph = Row { rowLocus = (Just (AtSegment index)), rowCells = [tshow index, tshow (phType ph), hex (phOffset ph),
 hex (phVAddr ph), hex (phFileSz ph), hex (phMemSz ph),
 hex (phAlign ph), segmentFlagLetters (phFlags ph)] }

sectionRow :: Int -> SectionHeader -> Row
sectionRow index sh = Row { rowLocus = (Just (AtSection index)), rowCells = [tshow index, shName sh, tshow (shType sh), hex (shAddr sh),
 hex (shOffset sh), hex (shSize sh),
 sectionFlagLetters (shFlags sh)] }

symbolTable :: Text -> [SectionHeader] -> [Symbol] -> Table
symbolTable title sections syms = Table { tableTitle = title, tableColumns = ["#", "name", "type", "bind", "value", "size", "section"], tableRows = (zipWith (symbolRow sections) [0 .. ] syms) }

symbolRow :: [SectionHeader] -> Int -> Symbol -> Row
symbolRow sections index sym = Row Nothing $
  [ tshow index,
  symName sym,
  tshow (symType sym),
  tshow (symBind sym)
  ] <> symbolDefinition sections sym

symbolDefinition :: [SectionHeader] -> Symbol -> [Text]
symbolDefinition sections sym
  | symShndx sym == SHN_UNDEF && T.null (symName sym) = ["", "", ""]
  | symShndx sym == SHN_UNDEF = ["", "", "import"]
  | otherwise = [hex (symValue sym), hex (symSize sym), resolveSymbolSection sections (symShndx sym)]

resolveSymbolSection :: [SectionHeader] -> SectionIndex -> Text
resolveSymbolSection _ SHN_UNDEF="undefined"
resolveSymbolSection _ SHN_ABS="absolute"
resolveSymbolSection _ SHN_COMMON="common"
resolveSymbolSection sections (SHN_INDEX n) = maybe (tshow n) shName (sections !? fromIntegral n)
resolveSymbolSection _ (SHN_OTHER n) = hex n

dynamicRow :: Int -> DynamicEntry -> Row
dynamicRow index entry = Row { rowLocus = (Just (AtDynEntry index)), rowCells = [tshow index, tshow (dynTag entry),
 renderDynamicValue (dynVal entry)] }

renderDynamicValue :: DynamicValue -> Text
renderDynamicValue (DynNumber value)      = hex value
renderDynamicValue (DynString text)       = text
renderDynamicValue (DynUnresolved offset) = hex offset <> " (unresolved string)"

overlayRow :: OverlayInfo -> Row
overlayRow info = Row { rowLocus = (Just AtOverlay), rowCells = [hex (overlayOffset info), hex (overlaySize info)] }

segmentFlagLetters :: SegmentFlags -> Text
segmentFlagLetters flags = flagLetters [(segReadable flags, 'R'), (segWritable flags, 'W'), (segExecutable flags, 'X')]

sectionFlagLetters :: SectionFlags -> Text
sectionFlagLetters flags = flagLetters [(shfWrite flags, 'W'), (shfAlloc flags, 'A'), (shfExecInstr flags, 'X')]

flagLetters :: [(Bool, Char)] -> Text
flagLetters = T.pack . map (\(isSet, letter) -> if isSet then letter else '-')

renderTables :: (Locus -> [Text]) -> [Table] -> Text
renderTables annotate = T.intercalate "\n" . map (renderTable annotate)

renderTable :: (Locus -> [Text]) -> Table -> Text
renderTable annotate (Table title columns rows) = T.unlines ((title <> ":") : map ("  " <>) body)
  where
    body
      | null rows = ["(none)"]
      | otherwise = headerLine <> zipWith (annotateLine annotate) rows rowLines
    (headerLine, rowLines) = splitAt (length headerCells) (alignColumns (headerCells <> map rowCells rows))
    headerCells = [columns | not (null columns)]

annotateLine :: (Locus -> [Text]) -> Row -> Text -> Text
annotateLine annotate row line = line <> foldMap ("  <- " <>) (foldMap annotate (rowLocus row))

alignColumns :: [[Text]] -> [Text]
alignColumns rows = map alignRow rows
  where 
    widths = map (maximum . map T.length) (transpose rows)
    alignRow = T.stripEnd . T.intercalate "  " .  zipWith(\width cell -> T.justifyLeft width ' ' cell ) widths

hex :: (Integral a, Show a) => a -> Text
hex value = "0x" <> T.pack (showHex value "")

tshow :: Show a => a -> Text
tshow = T.pack . show
