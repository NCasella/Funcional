{-# LANGUAGE OverloadedStrings #-}
module Elf.Dump (Row (..), Table (..), dumpTables, renderTables) where

import qualified Data.ByteString as BS
import Data.List (find, transpose)
import Data.Maybe (maybeToList)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word16, Word8)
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
  symbolTable "Dynamic Symbols" (filter symIsDynamic (symbols elf)),
  symbolTable "Symbols" (filter (not . symIsDynamic) (symbols elf)),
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

machineName :: Word16 -> Text
machineName 0x3e = "x86-64"
machineName 0xb7 = "AArch64"
machineName 0xf3 = "RISC-V"
machineName other = hex other

osAbiName :: Word8 -> Text
osAbiName 0 = "System V"
osAbiName 3 = "GNU/Linux"
osAbiName other = hex other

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

symbolTable :: Text -> [Symbol] -> Table
symbolTable title syms = Table { tableTitle = title, tableColumns = ["#", "name", "type", "bind", "value", "size", "section"], tableRows = (zipWith symbolRow [0 .. ] syms) } 

symbolRow :: Int -> Symbol -> Row
symbolRow index sym = Row Nothing $
  [ tshow index,
  symName sym,
  tshow (symType sym),
  tshow (symBind sym)
  ] <> symbolDefinition sym

symbolDefinition :: Symbol -> [Text]
symbolDefinition sym
  | symShndx sym == 0 && T.null (symName sym) = ["", "", ""]
  | symShndx sym == 0 = ["", "", "import"]
  | otherwise = [hex (symValue sym), hex (symSize sym), sectionIndexText (symShndx sym)]

sectionIndexText :: Word16 -> Text
sectionIndexText 0xfff1 = "absolute"
sectionIndexText index = tshow index

dynamicRow :: Int -> DynamicEntry -> Row
dynamicRow index entry = Row (Just (AtDynEntry index)) [tshow index, tshow (dynTag entry), renderDynamicValue (dynVal entry)]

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
