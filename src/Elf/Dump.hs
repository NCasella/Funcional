{-# LANGUAGE OverloadedStrings #-}
module Elf.Dump (Row (..), Table (..), dumpTables, renderTables) where

import qualified Data.ByteString as BS
import Data.List (find)
import Data.Maybe (maybeToList)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word16, Word8)
import Numeric (showHex)

import Elf.Types

data Row = Row { rowLocus :: Maybe Locus, rowText :: Text } deriving (Eq, Show)

data Table = Table { tableTitle :: Text, tableRows :: [Row] } deriving (Eq, Show)

dumpTables :: ElfFile -> [Table]
dumpTables elf =
  [ headerTable (elfHeader elf) (progHeaders elf),
  Table { tableTitle = "Program Headers", tableRows = (zipWith segmentRow [0 .. ] (progHeaders elf)) },
  Table { tableTitle = "Section Headers", tableRows = (zipWith sectionRow [0 .. ] (sectHeaders elf)) },
  Table { tableTitle = "Dynamic", tableRows = (zipWith dynamicRow [0 .. ] (dynEntries elf)) },
  symbolTable "Dynamic Symbols" (filter symIsDynamic (symbols elf)),
  symbolTable "Symbols" (filter (not . symIsDynamic) (symbols elf)),
  Table { tableTitle = "Overlay", tableRows = map overlayRow (maybeToList (overlay elf)) }
  ]

headerTable :: ElfHeader -> [ProgramHeader] -> Table
headerTable hdr phs = Table { tableTitle = "ELF Header", tableRows = [Row
   {rowLocus = Nothing,  rowText = (keyValue "Type" (tshow (ehType hdr)))},
 Row {rowLocus = Nothing,rowText = (keyValue "Machine" (machineName (ehMachine hdr)))},
 Row {rowLocus = Nothing,rowText = (keyValue "OS ABI" (osAbiName (ehOsAbi hdr)))},
 Row {rowLocus = (Just AtHeader),  rowText = (keyValue "Entry point" (hex (ehEntry hdr)))},
 Row {rowLocus = Nothing,rowText = (keyValue "Interpreter" (interpreterPath phs))},
 Row {rowLocus = Nothing,  rowText = (keyValue
                 "Program headers" (tableLocation (ehPhNum hdr) (ehPhOff hdr)))},
 Row {rowLocus = Nothing,  rowText = (keyValue
                 "Section headers" (tableLocation (ehShNum hdr) (ehShOff hdr)))}] }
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

segmentRow ::Int -> ProgramHeader -> Row
segmentRow index ph = Row (Just (AtSegment index)) $ indexed index
  [ keyValue "type"  (tshow (phType ph)),
  keyValue "offset" (hex (phOffset ph)),
  keyValue "vaddr" (hex (phVAddr ph)),
  keyValue "filesz" (hex (phFileSz ph)),
  keyValue "memsz" (hex (phMemSz ph)),
  keyValue "align" (hex (phAlign ph)),
  keyValue "flags" (segmentFlagLetters (phFlags ph))
  ]

sectionRow :: Int -> SectionHeader -> Row
sectionRow index sh = Row (Just (AtSection index)) $ indexed index
  [ keyValue "name"  (shName sh),
  keyValue "type"  (tshow (shType sh)),
  keyValue "addr"  (hex (shAddr sh)),
  keyValue "offset" (hex (shOffset sh)),
  keyValue "size"  (hex (shSize sh)),
  keyValue "flags" (sectionFlagLetters (shFlags sh))
  ]

symbolTable :: Text -> [Symbol] -> Table
symbolTable title syms = Table { tableTitle = title, tableRows = zipWith symbolRow [0 ..] syms }

symbolRow :: Int -> Symbol -> Row
symbolRow index sym = Row Nothing $ indexed index $
  [ keyValue "name" (symName sym),
  keyValue "type" (tshow (symType sym)),
  keyValue "bind" (tshow (symBind sym))
  ] <> symbolDefinition sym

symbolDefinition :: Symbol -> [Text]
symbolDefinition sym
  | symShndx sym == 0 && T.null (symName sym) = []
  | symShndx sym == 0 = ["import"]
  | otherwise =
      [ keyValue "value" (hex (symValue sym)),
      keyValue "size" (hex (symSize sym)),
      keyValue "section" (sectionIndexText (symShndx sym))
      ]

sectionIndexText :: Word16 -> Text
sectionIndexText 0xfff1 = "absolute"
sectionIndexText index = tshow index

dynamicRow:: Int -> DynamicEntry -> Row
dynamicRow index entry = Row (Just (AtDynEntry index)) $
  indexed index [keyValue (tshow (dynTag entry)) (renderDynamicValue (dynVal entry))]

renderDynamicValue :: DynamicValue -> Text
renderDynamicValue (DynNumber value)      = hex value
renderDynamicValue (DynString text)       = text
renderDynamicValue (DynUnresolved offset) = hex offset <> " (unresolved string)"

overlayRow :: OverlayInfo -> Row
overlayRow info = Row (Just AtOverlay) $
  T.intercalate ", " [keyValue "offset" (hex (overlayOffset info)), keyValue "size" (hex (overlaySize info))]

segmentFlagLetters ::SegmentFlags -> Text
segmentFlagLetters flags = flagLetters [(segReadable flags, 'R'), (segWritable flags, 'W'), (segExecutable flags, 'X')]

sectionFlagLetters ::SectionFlags -> Text
sectionFlagLetters flags = flagLetters [(shfWrite flags, 'W'), (shfAlloc flags, 'A'), (shfExecInstr flags, 'X')]

flagLetters ::[(Bool, Char)] -> Text
flagLetters = T.pack . map (\(isSet, letter) -> if isSet then letter else '-')

renderTables :: (Locus -> [Text]) -> [Table] -> Text
renderTables annotate = T.intercalate "\n" . map (renderTable annotate)

renderTable :: (Locus -> [Text]) -> Table -> Text
renderTable annotate (Table title rows) = T.unlines ((title <> ":") : map ("  " <>) body)
  where
    body | null rows = ["(none)"] | otherwise = map (renderRow annotate) rows

renderRow :: (Locus -> [Text]) -> Row -> Text
renderRow annotate row = rowText row <> foldMap ("  <- " <>) (foldMap annotate (rowLocus row))

indexed:: Int -> [Text] -> Text
indexed index pairs = "[" <> tshow index <> "] " <> T.intercalate ", " pairs

keyValue:: Text -> Text -> Text
keyValue key value = key <> ": " <> value

hex ::(Integral a, Show a) => a -> Text
hex value = "0x" <> T.pack (showHex value "")

tshow:: Show a => a -> Text
tshow = T.pack . show
